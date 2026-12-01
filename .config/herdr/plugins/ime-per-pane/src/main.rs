//! ime-per-pane - herdr plugin hook: remember the Windows IME mode per pane.
//!
//! The IME (Korean/English) mode belongs to the terminal window, so all herdr
//! panes share it.  On every `pane.focused` event this saves the current mode
//! as the mode of the previously focused pane, then switches to the mode saved
//! for the newly focused pane.  A pane seen for the first time keeps the
//! current mode if it runs an agent (Claude Code etc.), otherwise it gets
//! English.  A `pane.closed` event forgets that pane.
//!
//! Input (from herdr): HERDR_PLUGIN_EVENT, HERDR_PLUGIN_EVENT_JSON (pane_id),
//! HERDR_PLUGIN_STATE_DIR, HERDR_PLUGIN_CONTEXT_JSON ("focused_pane_agent" is
//! present for agent panes).
//! State: <state dir>/last-pane.txt and <state dir>/modes.txt ("pane<TAB>mode").
//! Log: <state dir>/ime-per-pane.log while the file <state dir>/debug exists.
//! Nothing is switched when the foreground window is not WezTerm.
#![windows_subsystem = "windows"]

use std::collections::BTreeMap;
use std::ffi::c_void;
use std::fs;
use std::io::Write;
use std::path::Path;
use std::time::Instant;

type Hwnd = *mut c_void;

#[link(name = "user32")]
extern "system" {
    fn GetForegroundWindow() -> Hwnd;
    fn GetWindowThreadProcessId(hwnd: Hwnd, pid: *mut u32) -> u32;
    fn SendMessageW(hwnd: Hwnd, msg: u32, wparam: usize, lparam: isize) -> isize;
}
#[link(name = "imm32")]
extern "system" {
    fn ImmGetDefaultIMEWnd(hwnd: Hwnd) -> Hwnd;
}
#[link(name = "kernel32")]
extern "system" {
    fn OpenProcess(access: u32, inherit: i32, pid: u32) -> *mut c_void;
    fn QueryFullProcessImageNameW(h: *mut c_void, flags: u32, name: *mut u16, size: *mut u32) -> i32;
    fn CloseHandle(h: *mut c_void) -> i32;
}

const WM_IME_CONTROL: u32 = 0x283;
const IMC_GETCONVERSIONMODE: usize = 1;
const IMC_SETCONVERSIONMODE: usize = 2;
const PROCESS_QUERY_LIMITED_INFORMATION: u32 = 0x1000;
const TERMINAL: &str = "wezterm-gui.exe";

/// Lower-case file name of the executable of process PID, or "".
fn process_name(pid: u32) -> String {
    unsafe {
        let h = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, 0, pid);
        if h.is_null() {
            return String::new();
        }
        let mut buf = [0u16; 1024];
        let mut len = buf.len() as u32;
        let ok = QueryFullProcessImageNameW(h, 0, buf.as_mut_ptr(), &mut len);
        CloseHandle(h);
        if ok == 0 {
            return String::new();
        }
        let path = String::from_utf16_lossy(&buf[..len as usize]);
        Path::new(&path)
            .file_name()
            .map(|s| s.to_string_lossy().to_lowercase())
            .unwrap_or_default()
    }
}

/// The string value of "KEY":"..." in JSON, without a JSON parser (the
/// values herdr sends here are plain ids).
fn json_string(json: &str, key: &str) -> Option<String> {
    let start = json.find(&format!("\"{key}\":\""))? + key.len() + 4;
    let end = json[start..].find('"')? + start;
    Some(json[start..end].to_string())
}

fn read_modes(file: &Path) -> BTreeMap<String, i64> {
    fs::read_to_string(file)
        .unwrap_or_default()
        .lines()
        .filter_map(|l| {
            let (k, v) = l.split_once('\t')?;
            Some((k.to_string(), v.trim().parse().ok()?))
        })
        .collect()
}

fn write_modes(file: &Path, modes: &BTreeMap<String, i64>) {
    let body: String = modes.iter().map(|(k, v)| format!("{k}\t{v}\n")).collect();
    let _ = fs::write(file, body);
}

fn main() {
    let start = Instant::now();
    let Ok(state_dir) = std::env::var("HERDR_PLUGIN_STATE_DIR") else {
        return;
    };
    let event = std::env::var("HERDR_PLUGIN_EVENT").unwrap_or_default();
    let event_json = std::env::var("HERDR_PLUGIN_EVENT_JSON").unwrap_or_default();
    let Some(pane) = json_string(&event_json, "pane_id")
        .or_else(|| std::env::var("HERDR_PANE_ID").ok())
    else {
        return;
    };
    let context = std::env::var("HERDR_PLUGIN_CONTEXT_JSON").unwrap_or_default();

    let state = Path::new(&state_dir);
    let _ = fs::create_dir_all(state);
    let debug = state.join("debug").exists();
    let log = |text: String| {
        if debug {
            if let Ok(mut f) = fs::OpenOptions::new()
                .create(true)
                .append(true)
                .open(state.join("ime-per-pane.log"))
            {
                let _ = writeln!(f, "{text} {}us", start.elapsed().as_micros());
            }
        }
    };
    let modes_file = state.join("modes.txt");
    let last_file = state.join("last-pane.txt");

    if event == "pane.closed" {
        let mut modes = read_modes(&modes_file);
        if modes.remove(&pane).is_some() {
            write_modes(&modes_file, &modes);
        }
        log(format!("{event} pane={pane} forgotten"));
        return;
    }

    let fg = unsafe { GetForegroundWindow() };
    let mut pid = 0u32;
    unsafe { GetWindowThreadProcessId(fg, &mut pid) };
    let name = process_name(pid);
    if name != TERMINAL {
        log(format!("{event} pane={pane} skip: foreground is {name}"));
        return;
    }
    let ime = unsafe { ImmGetDefaultIMEWnd(fg) };
    if ime.is_null() {
        return;
    }
    let current = unsafe { SendMessageW(ime, WM_IME_CONTROL, IMC_GETCONVERSIONMODE, 0) } as i64;

    let mut modes = read_modes(&modes_file);
    let last = fs::read_to_string(&last_file).unwrap_or_default().trim().to_string();
    if !last.is_empty() && last != pane {
        modes.insert(last.clone(), current);
    }
    let known = modes.get(&pane).copied();
    let agent = context.contains("\"focused_pane_agent\"");
    let target = known.unwrap_or(if agent { current } else { 0 });
    if target != current {
        unsafe { SendMessageW(ime, WM_IME_CONTROL, IMC_SETCONVERSIONMODE, target as isize) };
    }
    modes.insert(pane.clone(), target);
    write_modes(&modes_file, &modes);
    let _ = fs::write(&last_file, &pane);

    log(format!(
        "{event} pane={pane} last={last} current={current} target={target}{}",
        if known.is_some() { "" } else { " (new)" }
    ));
}
