using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Drawing;
using System.Drawing.Imaging;
using System.IO;
using System.Linq;
using System.Runtime.InteropServices;
using System.Text;
using System.Threading;
using System.Web.Script.Serialization;
using Microsoft.Win32;

// A mechanical bridge to Windows APIs. Test policy, retries, assertions and
// scenarios are in Gleam; this process only exposes scoped native operations.
internal static class NativeProbe
{
    private static readonly JavaScriptSerializer Json = new JavaScriptSerializer { MaxJsonLength = 16777216 };
    private static readonly Dictionary<int, Child> Children = new Dictionary<int, Child>();
    private static readonly Dictionary<long, WatchedProcess> Handles = new Dictionary<long, WatchedProcess>();
    private static int nextChild;
    private static long nextHandle;

    private sealed class WatchedProcess
    {
        internal IntPtr Handle;
        internal int Pid;
        internal string QueryError;
    }

    private sealed class Child : IDisposable
    {
        internal Process Process;
        internal readonly object Gate = new object();
        internal readonly Queue<string> Lines = new Queue<string>();
        internal readonly StringBuilder Output = new StringBuilder();
        internal readonly StringBuilder Error = new StringBuilder();
        internal bool OutputClosed;
        internal bool ErrorClosed;
        internal void Receive(string line, bool error)
        {
            lock (Gate)
            {
                if (line == null) { if (error) ErrorClosed = true; else OutputClosed = true; }
                else
                {
                    StringBuilder target = error ? Error : Output;
                    if (target.Length < 4194304) target.AppendLine(line);
                    if (!error) Lines.Enqueue(line);
                }
                Monitor.PulseAll(Gate);
            }
        }
        public void Dispose()
        {
            try { if (!Process.HasExited) Process.Kill(); } catch (InvalidOperationException) { }
            try { Process.WaitForExit(15000); } catch (InvalidOperationException) { }
            Process.Dispose();
        }
    }

    public static int Main(string[] args)
    {
        if (!String.IsNullOrEmpty(Environment.GetEnvironmentVariable("VP_ACCEPTANCE_FIXTURE_MODULE")))
            return GleamFixtureHost.Run(args);
        SetProcessDPIAware();
        if (args.Length == 4 && args[0] == "--capture")
        {
            try { Capture(new IntPtr(Int64.Parse(args[1])), Int32.Parse(args[2]), args[3]); return 0; }
            catch (Exception error) { Console.Error.WriteLine(error.Message); return 1; }
        }
        try
        {
            using (var input = new StreamReader(Console.OpenStandardInput(), new UTF8Encoding(false)))
            using (var output = new StreamWriter(Console.OpenStandardOutput(), new UTF8Encoding(false)) { AutoFlush = true })
            {
                string line;
                while ((line = input.ReadLine()) != null)
                {
                    try
                    {
                        var request = Json.Deserialize<Dictionary<string, object>>(line);
                        output.WriteLine(Json.Serialize(new { ok = true, value = Dispatch(request) }));
                    }
                    catch (Exception error) { output.WriteLine(Json.Serialize(new { ok = false, error = error.Message })); }
                }
            }
            return 0;
        }
        finally
        {
            Dispose();
        }
    }

    private static void Dispose()
    {
        foreach (Child child in Children.Values) child.Dispose();
        Children.Clear();
        foreach (WatchedProcess process in Handles.Values) CloseHandle(process.Handle);
        Handles.Clear();
    }

    private static string Text(Dictionary<string, object> value, string key) { return Convert.ToString(value[key]); }
    private static int Number(Dictionary<string, object> value, string key) { return Convert.ToInt32(value[key]); }
    private static IntPtr Pointer(Dictionary<string, object> value, string key) { return new IntPtr(Convert.ToInt64(value[key])); }
    private static object Dispatch(Dictionary<string, object> request)
    {
        string op = Text(request, "op");
        if (op == "dispose") { Dispose(); return true; }
        if (op == "pid") return Process.GetCurrentProcess().Id;
        if (op == "process_identity") return DescribeProcess(Handles[Convert.ToInt64(request["handle"])]);
        if (op == "process_start")
        {
            var info = new ProcessStartInfo(Text(request, "executable"));
            info.Arguments = String.Join(" ", ((System.Collections.IEnumerable)request["arguments"]).Cast<object>().Select(x => Quote(Convert.ToString(x))));
            info.UseShellExecute = false; info.CreateNoWindow = true;
            info.RedirectStandardInput = true; info.RedirectStandardOutput = true; info.RedirectStandardError = true;
            info.StandardOutputEncoding = new UTF8Encoding(false); info.StandardErrorEncoding = new UTF8Encoding(false);
            string cwd = Text(request, "cwd"); if (cwd.Length != 0) info.WorkingDirectory = cwd;
            object unset;
            if (request.TryGetValue("unset_environment", out unset))
                foreach (object name in (System.Collections.IEnumerable)unset) info.EnvironmentVariables.Remove(Convert.ToString(name));
            foreach (var pair in (Dictionary<string, object>)request["environment"]) info.EnvironmentVariables[pair.Key] = Convert.ToString(pair.Value);
            Child child = new Child { Process = new Process { StartInfo = info } };
            child.Process.OutputDataReceived += delegate(object sender, DataReceivedEventArgs e) { child.Receive(e.Data, false); };
            child.Process.ErrorDataReceived += delegate(object sender, DataReceivedEventArgs e) { child.Receive(e.Data, true); };
            child.Process.Start(); child.Process.BeginOutputReadLine(); child.Process.BeginErrorReadLine();
            int id = ++nextChild; Children.Add(id, child);
            return new { id = id, pid = child.Process.Id };
        }
        if (op.StartsWith("process_", StringComparison.Ordinal))
        {
            Child child = Children[Number(request, "id")];
            if (op == "process_write") { byte[] bytes = Convert.FromBase64String(Text(request, "base64")); child.Process.StandardInput.BaseStream.Write(bytes, 0, bytes.Length); child.Process.StandardInput.BaseStream.Flush(); return true; }
            if (op == "process_close_input") { child.Process.StandardInput.Close(); return true; }
            if (op == "process_kill") { if (!child.Process.HasExited) child.Process.Kill(); return true; }
            if (op == "process_poll") return child.Process.HasExited ? (object)child.Process.ExitCode : null;
            if (op == "process_output") { lock (child.Gate) return new { stdout = child.Output.ToString(), stderr = child.Error.ToString() }; }
            if (op == "process_wait")
            {
                Stopwatch clock = Stopwatch.StartNew(); int timeout = Number(request, "timeout");
                if (!child.Process.WaitForExit(timeout)) throw new TimeoutException("Process did not exit before deadline");
                lock (child.Gate)
                {
                    while (!child.OutputClosed || !child.ErrorClosed)
                    {
                        int remaining = timeout - (int)clock.ElapsedMilliseconds;
                        if (remaining <= 0) throw new TimeoutException("Process output did not close before deadline");
                        Monitor.Wait(child.Gate, remaining);
                    }
                    return new { code = child.Process.ExitCode, stdout = child.Output.ToString(), stderr = child.Error.ToString() };
                }
            }
            if (op == "process_line")
            {
                Stopwatch clock = Stopwatch.StartNew(); int timeout = Number(request, "timeout");
                lock (child.Gate)
                {
                    while (child.Lines.Count == 0 && !child.OutputClosed)
                    {
                        int remaining = timeout - (int)clock.ElapsedMilliseconds;
                        if (remaining <= 0) throw new TimeoutException("Process did not emit a line before deadline");
                        Monitor.Wait(child.Gate, remaining);
                    }
                    return child.Lines.Count == 0 ? null : child.Lines.Dequeue();
                }
            }
            if (op == "process_release") { child.Dispose(); Children.Remove(Number(request, "id")); return true; }
        }
        if (op == "processes")
        {
            long snapshotStarted;
            GetSystemTimePreciseAsFileTime(out snapshotStarted);
            return ProcessSnapshot().Select(entry =>
            {
                var errors = new List<string>();
                long? created = null;
                IntPtr handle = OpenProcess(0x1000, false, (int)entry.pid);
                if (handle == IntPtr.Zero) errors.Add(NativeError("OpenProcess(query)"));
                else { try { created = ProcessCreated(handle, errors); } finally { CloseHandle(handle); } }
                if (created.HasValue && created.Value > snapshotStarted)
                {
                    errors.Add("Process created after snapshot began; creation=" + created.Value + ", snapshot=" + snapshotStarted);
                    created = null;
                }
                return new { pid = entry.pid, parent = entry.parent, image = entry.image, created = created, error = String.Join("; ", errors) };
            }).ToArray();
        }
        if (op == "open_process")
        {
            int watchedPid = Number(request, "pid");
            string queryError = "";
            IntPtr handle = OpenProcess(0x101000, false, watchedPid);
            if (handle == IntPtr.Zero)
            {
                queryError = NativeError("OpenProcess(query)");
                handle = OpenProcess(0x100000, false, watchedPid);
            }
            if (handle == IntPtr.Zero) return 0;
            long id = ++nextHandle;
            Handles.Add(id, new WatchedProcess { Handle = handle, Pid = watchedPid, QueryError = queryError });
            return id;
        }
        if (op == "wait_handle") return WaitForSingleObject(Handles[Convert.ToInt64(request["handle"])].Handle, (uint)Number(request, "timeout"));
        if (op == "close_handle") { long id = Convert.ToInt64(request["handle"]); CloseHandle(Handles[id].Handle); Handles.Remove(id); return true; }
        if (op == "short_path") { var path = new StringBuilder(32768); if (GetShortPathName(Text(request, "path"), path, (uint)path.Capacity) == 0) throw new System.ComponentModel.Win32Exception(); return path.ToString(); }
        if (op == "canonical_path")
        {
            IntPtr handle = CreateFile(Text(request, "path"), 0, 7, IntPtr.Zero, 3, 0x02000000, IntPtr.Zero);
            if (handle == new IntPtr(-1)) throw new System.ComponentModel.Win32Exception();
            try { var path = new StringBuilder(32768); if (GetFinalPathNameByHandle(handle, path, (uint)path.Capacity, 0) == 0) throw new System.ComponentModel.Win32Exception(); return path.ToString(); }
            finally { CloseHandle(handle); }
        }
        if (op == "registry_value")
        {
            using (RegistryKey root = RegistryKey.OpenBaseKey(RegistryHive.LocalMachine, Number(request, "view") == 32 ? RegistryView.Registry32 : RegistryView.Registry64))
            using (RegistryKey key = root.OpenSubKey(Text(request, "key"))) return key == null ? null : key.GetValue(Text(request, "name"));
        }
        if (op == "windows")
        {
            var allowed = new HashSet<int>(((System.Collections.IEnumerable)request["pids"]).Cast<object>().Select(Convert.ToInt32));
            var windows = new List<object>();
            EnumWindows(delegate(IntPtr window, IntPtr parameter) { if (allowed.Contains(Pid(window)) && IsWindowVisible(window)) windows.Add(Describe(window)); return true; }, IntPtr.Zero);
            return windows;
        }
        IntPtr hwnd = Pointer(request, "handle"); int pid = Number(request, "pid");
        if (op == "exists") return IsWindow(hwnd) && Pid(hwnd) == pid;
        if (!IsWindow(hwnd) || Pid(hwnd) != pid) throw new InvalidOperationException("Window ownership changed");
        if (op == "describe") return Describe(hwnd);
        if (op == "children") { var children = new List<object>(); EnumChildWindows(hwnd, delegate(IntPtr child, IntPtr parameter) { if (Pid(child) == pid) children.Add(Describe(child)); return true; }, IntPtr.Zero); return children; }
        if (op == "post") return PostMessage(hwnd, (uint)Number(request, "message"), Pointer(request, "wparam"), Pointer(request, "lparam"));
        if (op == "send") return Send(hwnd, (uint)Number(request, "message"), Pointer(request, "wparam"), Pointer(request, "lparam")).ToInt64();
        if (op == "send_text")
        {
            IntPtr text = Marshal.StringToHGlobalUni(Text(request, "text"));
            try { return Send(hwnd, (uint)Number(request, "message"), Pointer(request, "wparam"), text).ToInt64(); }
            finally { Marshal.FreeHGlobal(text); }
        }
        if (op == "read_text")
        {
            int length = checked((int)Send(hwnd, 0x000E, IntPtr.Zero, IntPtr.Zero));
            if (length > 1048576) throw new InvalidOperationException("Native text exceeds limit");
            IntPtr text = Marshal.AllocHGlobal((length + 1) * 2);
            try { Send(hwnd, 0x000D, new IntPtr(length + 1), text); return Marshal.PtrToStringUni(text); }
            finally { Marshal.FreeHGlobal(text); }
        }
        if (op == "capture")
        {
            string path = Text(request, "path");
            var info = new ProcessStartInfo(Process.GetCurrentProcess().MainModule.FileName,
                "--capture " + hwnd.ToInt64() + " " + pid + " " + Quote(path)) { UseShellExecute = false, CreateNoWindow = true };
            using (Process capture = Process.Start(info))
            {
                if (!capture.WaitForExit(10000)) { capture.Kill(); throw new TimeoutException("Native window capture exceeded its deadline"); }
                if (capture.ExitCode != 0) throw new InvalidOperationException("Native window capture failed");
            }
            return path;
        }
        throw new InvalidOperationException("Unknown primitive: " + op);
    }

    internal static string Quote(string value)
    {
        StringBuilder result = new StringBuilder("\""); int slashes = 0;
        foreach (char c in value)
        {
            if (c == '\\') { slashes++; continue; }
            if (c == '"') result.Append('\\', slashes * 2 + 1).Append(c);
            else result.Append('\\', slashes).Append(c);
            slashes = 0;
        }
        return result.Append('\\', slashes * 2).Append('"').ToString();
    }

    private static string NativeError(string operation)
    {
        return operation + ": " + new System.ComponentModel.Win32Exception(Marshal.GetLastWin32Error()).Message;
    }

    private static long? ProcessCreated(IntPtr handle, List<string> errors)
    {
        long created, exit, kernel, user;
        if (GetProcessTimes(handle, out created, out exit, out kernel, out user)) return created;
        errors.Add(NativeError("GetProcessTimes"));
        return null;
    }

    private static List<ProcessEntry> ProcessSnapshot()
    {
        var entries = new List<ProcessEntry>();
        IntPtr snapshot = CreateToolhelp32Snapshot(2, 0);
        if (snapshot == new IntPtr(-1)) throw new System.ComponentModel.Win32Exception();
        try
        {
            ProcessEntry entry = new ProcessEntry(); entry.size = (uint)Marshal.SizeOf(typeof(ProcessEntry));
            bool more = Process32First(snapshot, ref entry);
            while (more) { entries.Add(entry); more = Process32Next(snapshot, ref entry); }
        }
        finally { CloseHandle(snapshot); }
        return entries;
    }

    private static object DescribeProcess(WatchedProcess process)
    {
        var errors = new List<string>();
        string image = null;
        long? created = null;
        int? parent = null;
        if (process.QueryError.Length != 0) errors.Add(process.QueryError);
        else
        {
            created = ProcessCreated(process.Handle, errors);
            var path = new StringBuilder(32768); uint size = (uint)path.Capacity;
            if (QueryFullProcessImageName(process.Handle, 0, path, ref size)) image = path.ToString();
            else errors.Add(NativeError("QueryFullProcessImageName"));
        }
        try
        {
            foreach (ProcessEntry entry in ProcessSnapshot())
                if (entry.pid == process.Pid) { parent = (int)entry.parent; break; }
        }
        catch (System.ComponentModel.Win32Exception error) { errors.Add("ProcessSnapshot: " + error.Message); }
        return new { pid = process.Pid, parent = parent, image = image, created = created,
            status = WaitForSingleObject(process.Handle, 0), error = String.Join("; ", errors) };
    }
    private static int Pid(IntPtr hwnd) { uint pid; GetWindowThreadProcessId(hwnd, out pid); return (int)pid; }
    private static object Describe(IntPtr hwnd)
    {
        var title = new StringBuilder(Math.Min(GetWindowTextLength(hwnd) + 1, 65536)); GetWindowText(hwnd, title, title.Capacity);
        var kind = new StringBuilder(256); GetClassName(hwnd, kind, kind.Capacity);
        return new { handle = hwnd.ToInt64(), pid = Pid(hwnd), title = title.ToString(), class_name = kind.ToString(),
            visible = IsWindowVisible(hwnd), enabled = IsWindowEnabled(hwnd), control_id = GetDlgCtrlID(hwnd),
            owner_handle = GetWindow(hwnd, 4).ToInt64(), parent_handle = GetParent(hwnd).ToInt64() };
    }
    private static IntPtr Send(IntPtr hwnd, uint message, IntPtr wparam, IntPtr lparam)
    {
        IntPtr result;
        if (SendMessageTimeout(hwnd, message, wparam, lparam, 0x23, 2000, out result) == IntPtr.Zero)
            throw new TimeoutException("Native control did not respond before deadline");
        return result;
    }
    private static void Capture(IntPtr hwnd, int pid, string path)
    {
        if (!IsWindow(hwnd) || Pid(hwnd) != pid) throw new InvalidOperationException("Window ownership changed");
        RectangleBounds bounds; if (!GetWindowRect(hwnd, out bounds)) throw new System.ComponentModel.Win32Exception();
        int width = bounds.right - bounds.left, height = bounds.bottom - bounds.top;
        if (width <= 0 || width > 8192 || height <= 0 || height > 8192) throw new InvalidOperationException("Unexpected native dimensions");
        using (var bitmap = new Bitmap(width, height))
        using (Graphics graphics = Graphics.FromImage(bitmap))
        {
            IntPtr dc = graphics.GetHdc();
            try { if (!PrintWindow(hwnd, dc, 2)) throw new System.ComponentModel.Win32Exception(); }
            finally { graphics.ReleaseHdc(dc); }
            Directory.CreateDirectory(Path.GetDirectoryName(Path.GetFullPath(path))); bitmap.Save(path, ImageFormat.Png);
        }
    }

    private delegate bool Enumerate(IntPtr hwnd, IntPtr parameter);
    [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)] private struct ProcessEntry { public uint size, usage, pid; public UIntPtr heap; public uint module, threads, parent; public int priority; public uint flags; [MarshalAs(UnmanagedType.ByValTStr, SizeConst = 260)] public string image; }
    [StructLayout(LayoutKind.Sequential)] private struct RectangleBounds { public int left, top, right, bottom; }
    [DllImport("kernel32.dll", SetLastError = true)] private static extern IntPtr CreateToolhelp32Snapshot(uint flags, uint pid);
    [DllImport("kernel32.dll")] private static extern void GetSystemTimePreciseAsFileTime(out long time);
    [DllImport("kernel32.dll", EntryPoint = "Process32FirstW", CharSet = CharSet.Unicode)] private static extern bool Process32First(IntPtr snapshot, ref ProcessEntry entry);
    [DllImport("kernel32.dll", EntryPoint = "Process32NextW", CharSet = CharSet.Unicode)] private static extern bool Process32Next(IntPtr snapshot, ref ProcessEntry entry);
    [DllImport("kernel32.dll")] private static extern bool CloseHandle(IntPtr handle);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern IntPtr OpenProcess(uint access, bool inherit, int pid);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool GetProcessTimes(IntPtr process, out long creation, out long exit, out long kernel, out long user);
    [DllImport("kernel32.dll", SetLastError = true, CharSet = CharSet.Unicode)] private static extern bool QueryFullProcessImageName(IntPtr process, uint flags, StringBuilder name, ref uint size);
    [DllImport("kernel32.dll")] private static extern uint WaitForSingleObject(IntPtr handle, uint timeout);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode)] private static extern uint GetShortPathName(string path, StringBuilder output, uint capacity);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)] private static extern IntPtr CreateFile(string path, uint access, uint share, IntPtr security, uint creation, uint flags, IntPtr template);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode)] private static extern uint GetFinalPathNameByHandle(IntPtr file, StringBuilder path, uint size, uint flags);
    [DllImport("user32.dll")] private static extern bool SetProcessDPIAware();
    [DllImport("user32.dll")] private static extern bool EnumWindows(Enumerate callback, IntPtr parameter);
    [DllImport("user32.dll")] private static extern bool EnumChildWindows(IntPtr parent, Enumerate callback, IntPtr parameter);
    [DllImport("user32.dll")] private static extern uint GetWindowThreadProcessId(IntPtr hwnd, out uint pid);
    [DllImport("user32.dll", CharSet = CharSet.Unicode)] private static extern int GetWindowTextLength(IntPtr hwnd);
    [DllImport("user32.dll", CharSet = CharSet.Unicode)] private static extern int GetWindowText(IntPtr hwnd, StringBuilder output, int capacity);
    [DllImport("user32.dll", CharSet = CharSet.Unicode)] private static extern int GetClassName(IntPtr hwnd, StringBuilder output, int capacity);
    [DllImport("user32.dll")] private static extern int GetDlgCtrlID(IntPtr hwnd);
    [DllImport("user32.dll")] private static extern IntPtr GetParent(IntPtr hwnd);
    [DllImport("user32.dll")] private static extern IntPtr GetWindow(IntPtr hwnd, uint command);
    [DllImport("user32.dll")] private static extern bool IsWindow(IntPtr hwnd);
    [DllImport("user32.dll")] private static extern bool IsWindowVisible(IntPtr hwnd);
    [DllImport("user32.dll")] private static extern bool IsWindowEnabled(IntPtr hwnd);
    [DllImport("user32.dll", CharSet = CharSet.Unicode)] private static extern bool PostMessage(IntPtr hwnd, uint message, IntPtr wparam, IntPtr lparam);
    [DllImport("user32.dll", CharSet = CharSet.Unicode)] private static extern IntPtr SendMessageTimeout(IntPtr hwnd, uint message, IntPtr wparam, IntPtr lparam, uint flags, uint timeout, out IntPtr result);
    [DllImport("user32.dll")] private static extern bool GetWindowRect(IntPtr hwnd, out RectangleBounds rectangle);
    [DllImport("user32.dll")] private static extern bool PrintWindow(IntPtr hwnd, IntPtr dc, uint flags);
}
