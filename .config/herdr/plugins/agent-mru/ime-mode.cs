// ime-mode: read or set the Windows IME of the foreground window (the terminal hosting herdr).
//   ime-mode get            -> "<process> open=<0|1> conv=0x<hex> mode=<ko|en>"
//   ime-mode set ko|en      -> Korean: IME open + native (Hangul) conversion; English: alphanumeric
// Only acts when the foreground window belongs to wezterm-gui (exit code 2 otherwise), so a
// late hook never changes the IME of another application the user switched to.
using System;
using System.Diagnostics;
using System.Runtime.InteropServices;

static class ImeMode {
    [DllImport("user32.dll")] static extern IntPtr GetForegroundWindow();
    [DllImport("user32.dll")] static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
    [DllImport("imm32.dll")] static extern IntPtr ImmGetDefaultIMEWnd(IntPtr h);
    [DllImport("user32.dll")] static extern IntPtr SendMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
    const uint WM_IME_CONTROL = 0x283;
    const int GETCONVERSIONMODE = 1, SETCONVERSIONMODE = 2, GETOPENSTATUS = 5, SETOPENSTATUS = 6;
    const int NATIVE = 1;

    static int Main(string[] args) {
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
            if (args[1] == "ko") {
                SendMessage(ime, WM_IME_CONTROL, (IntPtr)SETOPENSTATUS, (IntPtr)1);
                SendMessage(ime, WM_IME_CONTROL, (IntPtr)SETCONVERSIONMODE, (IntPtr)(conv | NATIVE));
            } else {
                SendMessage(ime, WM_IME_CONTROL, (IntPtr)SETCONVERSIONMODE, (IntPtr)(conv & ~NATIVE));
            }
            Console.WriteLine(proc + " set " + args[1]);
            return 0;
        }
        Console.WriteLine(string.Format("{0} open={1} conv=0x{2:X} mode={3}", proc, open, conv, mode));
        return 0;
    }
}
