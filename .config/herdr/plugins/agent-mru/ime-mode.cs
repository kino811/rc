// ime-mode: read or set the Windows IME of the foreground window (the terminal hosting herdr).
//   ime-mode get            -> "<process> open=<0|1> conv=0x<hex> mode=<ko|en>"
//   ime-mode set ko|en      -> Korean: IME open + native (Hangul) conversion; English: alphanumeric
//   ime-mode has-descendant <pid> <name-prefix>  -> exit 0 if a descendant process of <pid>
//                           has a name starting with <name-prefix> (e.g. emacs), 1 otherwise
// Only acts when the foreground window belongs to wezterm-gui (exit code 2 otherwise), so a
// late hook never changes the IME of another application the user switched to.
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Runtime.InteropServices;

static class ImeMode {
    [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)]
    struct PROCESSENTRY32 {
        public uint dwSize, cntUsage, th32ProcessID; public IntPtr th32DefaultHeapID;
        public uint th32ModuleID, cntThreads, th32ParentProcessID; public int pcPriClassBase;
        public uint dwFlags; [MarshalAs(UnmanagedType.ByValTStr, SizeConst = 260)] public string szExeFile;
    }
    [DllImport("kernel32.dll", SetLastError = true)] static extern IntPtr CreateToolhelp32Snapshot(uint flags, uint pid);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode)] static extern bool Process32FirstW(IntPtr snap, ref PROCESSENTRY32 e);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode)] static extern bool Process32NextW(IntPtr snap, ref PROCESSENTRY32 e);
    [DllImport("kernel32.dll")] static extern bool CloseHandle(IntPtr h);

    // Walk the process tree below root once (one snapshot, no WMI).
    static bool HasDescendant(uint root, string prefix) {
        var children = new Dictionary<uint, List<KeyValuePair<uint, string>>>();
        IntPtr snap = CreateToolhelp32Snapshot(2 /* TH32CS_SNAPPROCESS */, 0);
        try {
            var e = new PROCESSENTRY32(); e.dwSize = (uint)Marshal.SizeOf(typeof(PROCESSENTRY32));
            for (bool ok = Process32FirstW(snap, ref e); ok; ok = Process32NextW(snap, ref e)) {
                List<KeyValuePair<uint, string>> list;
                if (!children.TryGetValue(e.th32ParentProcessID, out list)) children[e.th32ParentProcessID] = list = new List<KeyValuePair<uint, string>>();
                if (e.th32ProcessID != e.th32ParentProcessID) list.Add(new KeyValuePair<uint, string>(e.th32ProcessID, e.szExeFile));
            }
        } finally { CloseHandle(snap); }
        var queue = new Queue<uint>(); queue.Enqueue(root);
        var seen = new HashSet<uint>();
        while (queue.Count > 0) {
            uint cur = queue.Dequeue();
            if (!seen.Add(cur)) continue;
            List<KeyValuePair<uint, string>> kids;
            if (!children.TryGetValue(cur, out kids)) continue;
            foreach (var k in kids) {
                if (k.Value.StartsWith(prefix, StringComparison.OrdinalIgnoreCase)) return true;
                queue.Enqueue(k.Key);
            }
        }
        return false;
    }
    [DllImport("user32.dll")] static extern IntPtr GetForegroundWindow();
    [DllImport("user32.dll")] static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
    [DllImport("imm32.dll")] static extern IntPtr ImmGetDefaultIMEWnd(IntPtr h);
    [DllImport("user32.dll")] static extern IntPtr SendMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
    const uint WM_IME_CONTROL = 0x283;
    const int GETCONVERSIONMODE = 1, SETCONVERSIONMODE = 2, GETOPENSTATUS = 5, SETOPENSTATUS = 6;
    const int NATIVE = 1;
    const byte VK_HANGUL = 0x15;
    const uint KEYEVENTF_KEYUP = 2;
    [DllImport("user32.dll")] static extern void keybd_event(byte vk, byte scan, uint flags, UIntPtr extra);

    static int Main(string[] args) {
        if (args.Length >= 3 && args[0] == "has-descendant") {
            uint root; if (!uint.TryParse(args[1], out root)) return 1;
            return HasDescendant(root, args[2]) ? 0 : 1;
        }
        IntPtr fg = GetForegroundWindow();
        uint pid; GetWindowThreadProcessId(fg, out pid);
        string proc = "";
        try { proc = Process.GetProcessById((int)pid).ProcessName; } catch { }
        IntPtr ime = ImmGetDefaultIMEWnd(fg);
        int open = (int)SendMessage(ime, WM_IME_CONTROL, (IntPtr)GETOPENSTATUS, IntPtr.Zero);
        int conv = (int)SendMessage(ime, WM_IME_CONTROL, (IntPtr)GETCONVERSIONMODE, IntPtr.Zero);
        string mode = (open != 0 && (conv & NATIVE) != 0) ? "ko" : "en";

        if (args.Length >= 2 && args[0] == "set") {
            if (!proc.Equals("wezterm-gui", StringComparison.OrdinalIgnoreCase)) { Console.WriteLine(proc + " skip"); return 2; }
            if (args[1] == mode) { Console.WriteLine(proc + " already " + mode); return 0; }
            bool wantKo = args[1] == "ko";
            if (wantKo && open == 0) {
                SendMessage(ime, WM_IME_CONTROL, (IntPtr)SETOPENSTATUS, (IntPtr)1);
                conv = (int)SendMessage(ime, WM_IME_CONTROL, (IntPtr)GETCONVERSIONMODE, IntPtr.Zero);
            }
            // Toggle with the Hangul key (VK_HANGUL) so the IME switches itself and the taskbar
            // input indicator follows; WM_IME_CONTROL alone changes the mode but not the indicator.
            if (((conv & NATIVE) != 0) != wantKo) {
                keybd_event(VK_HANGUL, 0, 0, UIntPtr.Zero);
                keybd_event(VK_HANGUL, 0, KEYEVENTF_KEYUP, UIntPtr.Zero);
                System.Threading.Thread.Sleep(80);
                conv = (int)SendMessage(ime, WM_IME_CONTROL, (IntPtr)GETCONVERSIONMODE, IntPtr.Zero);
            }
            string how = "key";
            if (((conv & NATIVE) != 0) != wantKo) {   // the key did not take: set the mode directly
                SendMessage(ime, WM_IME_CONTROL, (IntPtr)SETCONVERSIONMODE, (IntPtr)(wantKo ? (conv | NATIVE) : (conv & ~NATIVE)));
                how = "direct";
            }
            Console.WriteLine(proc + " set " + args[1] + " (" + how + ")");
            return 0;
        }
        Console.WriteLine(string.Format("{0} open={1} conv=0x{2:X} mode={3}", proc, open, conv, mode));
        return 0;
    }
}
