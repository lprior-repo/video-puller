using System;
using System.Collections.Generic;
using System.ComponentModel;
using System.Diagnostics;
using System.Drawing;
using System.Drawing.Drawing2D;
using System.Globalization;
using System.IO;
using System.Net;
using System.Runtime.InteropServices;
using System.Security.Cryptography;
using System.Security.Principal;
using System.Text;
using System.Text.RegularExpressions;
using System.Threading;
using System.Threading.Tasks;
using System.Web.Script.Serialization;
using System.Windows.Forms;

internal static class VideoPullerDesktop
{
    [STAThread]
    private static int Main(string[] arguments)
    {
        bool control = Array.IndexOf(arguments, "--quit") >= 0;
        Mutex instance = null;
        bool acquired = false;
        try
        {
            DesktopOptions options = DesktopOptions.Parse(arguments);
            string identity = InstanceIdentity(options.InstallRoot);
            instance = new Mutex(false, identity + "-instance");
            try { acquired = instance.WaitOne(0); }
            catch (AbandonedMutexException) { acquired = true; }
            if (!acquired)
            {
                if (options.Background && !options.Quit) return 0;
                SignalExisting(identity + (options.Quit ? "-quit" : "-open"));
                if (!options.Quit) return 0;
                try { acquired = instance.WaitOne(45000); }
                catch (AbandonedMutexException) { acquired = true; }
                return acquired ? 0 : 2;
            }
            Installation installation = Installation.Load(options.InstallRoot);
            using (DesktopLog log = new DesktopLog(installation.StateDirectory))
            using (DesktopServer server = new DesktopServer(installation, log))
            {
                if (options.Quit) { server.Stop(); return 0; }
                Application.EnableVisualStyles();
                Application.SetCompatibleTextRenderingDefault(false);
                using (EventWaitHandle open = new EventWaitHandle(false, EventResetMode.AutoReset, identity + "-open"))
                using (EventWaitHandle quit = new EventWaitHandle(false, EventResetMode.AutoReset, identity + "-quit"))
                using (DesktopContext context = new DesktopContext(options, installation, server, log, open, quit))
                    Application.Run(context);
            }
            return 0;
        }
        catch (Exception exception)
        {
            if (!control)
                MessageBox.Show("Video Puller couldn't open. Run the installer again to repair the application.\n\n" + exception.Message,
                    "Video Puller", MessageBoxButtons.OK, MessageBoxIcon.Error);
            return 1;
        }
        finally
        {
            if (acquired && instance != null) instance.ReleaseMutex();
            if (instance != null) instance.Dispose();
        }
    }

    internal static string InstanceIdentity(string installRoot)
    {
        string user = WindowsIdentity.GetCurrent().User.Value;
        using (SHA256 hash = SHA256.Create())
            return "Global\\VideoPullerDesktop-" + BitConverter.ToString(hash.ComputeHash(
                Encoding.UTF8.GetBytes(user + "\0" + Installation.FullPath(installRoot).ToUpperInvariant())))
                .Replace("-", "").ToLowerInvariant();
    }

    private static void SignalExisting(string name)
    {
        Stopwatch deadline = Stopwatch.StartNew();
        while (true)
        {
            try { using (EventWaitHandle signal = EventWaitHandle.OpenExisting(name)) { signal.Set(); return; } }
            catch (WaitHandleCannotBeOpenedException)
            {
                if (deadline.ElapsedMilliseconds >= 5000) throw new InvalidOperationException("The existing window is still starting. Try again in a moment.");
                Thread.Sleep(100);
            }
        }
    }
}

internal sealed class DesktopOptions
{
    internal string InstallRoot = AppDomain.CurrentDomain.BaseDirectory;
    internal string CaptureDirectory;
    internal bool Background;
    internal bool Quit;
    internal static DesktopOptions Parse(string[] arguments)
    {
        DesktopOptions result = new DesktopOptions();
        for (int index = 0; index < arguments.Length; index++)
        {
            string argument = arguments[index];
            if (argument == "--background") result.Background = true;
            else if (argument == "--quit") result.Quit = true;
            else if (argument == "--install-root" || argument == "--capture-ui")
            {
                if (++index == arguments.Length) throw new ArgumentException("A folder is required.");
                if (argument == "--install-root") result.InstallRoot = arguments[index];
                else result.CaptureDirectory = Path.GetFullPath(arguments[index]);
            }
            else throw new ArgumentException("Unknown desktop option.");
        }
        result.InstallRoot = Installation.FullPath(result.InstallRoot);
        return result;
    }
}

internal sealed class Installation
{
    internal string Root;
    internal string StateDirectory;
    internal string MediaDirectory;
    internal string Helper;
    internal string Script;
    internal string JellyfinUrl;
    internal int Port;
    internal string Dashboard { get { return "http://127.0.0.1:" + Port.ToString(CultureInfo.InvariantCulture) + "/"; } }
    internal string ServerJournal { get { return Path.Combine(StateDirectory, "run", "server"); } }

    internal static Installation Load(string root)
    {
        root = FullPath(root);
        Dictionary<string, object> record = ReadJson(Path.Combine(root, "installation.json"));
        if (Integer(record, "schema_version") != 1) throw new InvalidOperationException("The installation record is not supported.");
        string release = Text(record, "release_id");
        if (!Regex.IsMatch(release, "^win-[0-9a-f]{12}$")) throw new InvalidOperationException("The installed release is invalid.");
        string configPath = Text(record, "config_path");
        if (!Path.IsPathRooted(configPath)) throw new InvalidOperationException("The settings location is invalid.");
        Dictionary<string, object> config = ReadJson(configPath);
        if (Integer(config, "schema_version") != 1 || !String.Equals(FullPath(Text(config, "install_root")), root, StringComparison.OrdinalIgnoreCase))
            throw new InvalidOperationException("The settings belong to a different installation.");
        Installation result = new Installation();
        result.Root = root;
        result.StateDirectory = FullPath(Text(config, "state_directory"));
        result.MediaDirectory = FullPath(Text(config, "media_directory"));
        result.Port = Integer(config, "port");
        if (result.Port < 1024 || result.Port > 65535 || !Within(FullPath(configPath), result.StateDirectory))
            throw new InvalidOperationException("The local address or settings location is invalid.");
        result.Script = Path.Combine(root, "VideoPuller.ps1");
        result.Helper = Path.Combine(root, "releases", release, "tools", "vp-process.exe");
        if (!File.Exists(result.Script) || !File.Exists(result.Helper)) throw new FileNotFoundException("Some application files are missing.");
        result.JellyfinUrl = "http://127.0.0.1:8096/";
        object jellyfin;
        if (config.TryGetValue("jellyfin", out jellyfin) && jellyfin is Dictionary<string, object>)
        {
            object address;
            if (((Dictionary<string, object>)jellyfin).TryGetValue("url", out address) && address is string && !String.IsNullOrWhiteSpace((string)address))
            {
                Uri uri;
                if (!Uri.TryCreate((string)address, UriKind.Absolute, out uri) ||
                    (uri.Scheme != "http" && uri.Scheme != "https") || !String.IsNullOrEmpty(uri.UserInfo))
                    throw new InvalidOperationException("The Jellyfin address is invalid.");
                result.JellyfinUrl = uri.AbsoluteUri;
            }
        }
        return result;
    }

    internal static Dictionary<string, object> ReadJson(string path)
    {
        FileInfo file = new FileInfo(path);
        if (!file.Exists || file.Length > 65536) throw new InvalidOperationException("Application settings are missing or too large.");
        return Json(File.ReadAllText(path, Encoding.UTF8));
    }
    internal static Dictionary<string, object> Json(string text)
    {
        JavaScriptSerializer serializer = new JavaScriptSerializer();
        serializer.MaxJsonLength = 65536;
        serializer.RecursionLimit = 16;
        Dictionary<string, object> value = serializer.DeserializeObject(text) as Dictionary<string, object>;
        if (value == null) throw new InvalidOperationException("Application settings could not be read.");
        return value;
    }
    internal static string Text(Dictionary<string, object> value, string key)
    {
        object field;
        if (!value.TryGetValue(key, out field) || !(field is string) || String.IsNullOrWhiteSpace((string)field))
            throw new InvalidOperationException("A required setting is missing: " + key);
        return (string)field;
    }
    internal static int Integer(Dictionary<string, object> value, string key)
    {
        object field;
        if (!value.TryGetValue(key, out field) || !(field is int)) throw new InvalidOperationException("A numeric setting is invalid: " + key);
        return (int)field;
    }
    internal static string FullPath(string path)
    {
        if (String.IsNullOrWhiteSpace(path) || !Path.IsPathRooted(path)) throw new InvalidOperationException("An absolute folder path is required.");
        string full = Path.GetFullPath(path);
        string root = Path.GetPathRoot(full);
        if (full.Length > root.Length) full = full.TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);
        // Resolve the existing ancestor so 8.3 names, junctions and long paths
        // describe the same installation and cannot bypass the internal-file guard.
        if (Directory.Exists(full) || File.Exists(full)) return NativeDesktop.CanonicalPath(full);
        string parent = Path.GetDirectoryName(full);
        return String.IsNullOrEmpty(parent) ? full : Path.Combine(FullPath(parent), Path.GetFileName(full));
    }
    internal static bool Within(string path, string root)
    {
        return String.Equals(path, root, StringComparison.OrdinalIgnoreCase) ||
            path.StartsWith(root.TrimEnd(Path.DirectorySeparatorChar) + Path.DirectorySeparatorChar, StringComparison.OrdinalIgnoreCase);
    }
}

internal sealed class DesktopLog : IDisposable
{
    private readonly object gate = new object();
    private readonly string directory;
    private StreamWriter writer;
    private bool disposed;
    internal string FilePath { get { return Path.Combine(directory, "desktop.log"); } }
    internal DesktopLog(string state)
    {
        directory = Path.Combine(state, "logs");
        Directory.CreateDirectory(directory);
        Open();
    }
    private void Open() { writer = new StreamWriter(new FileStream(FilePath, FileMode.Append, FileAccess.Write, FileShare.ReadWrite), new UTF8Encoding(false)); writer.AutoFlush = true; }
    internal void Write(string text)
    {
        if (text == null) return;
        lock (gate)
        {
            if (disposed) return;
            try
            {
                if (writer == null) Open();
                if (writer.BaseStream.Length > 4 * 1024 * 1024)
                {
                    writer.Dispose();
                    writer = null;
                    string oldest = Path.Combine(directory, "desktop.2.log");
                    if (File.Exists(oldest)) File.Delete(oldest);
                    string previous = Path.Combine(directory, "desktop.1.log");
                    if (File.Exists(previous)) File.Move(previous, oldest);
                    File.Move(FilePath, previous);
                    Open();
                }
                writer.WriteLine(DateTime.UtcNow.ToString("o", CultureInfo.InvariantCulture) + " " + text);
            }
            catch (IOException) { }
            catch (UnauthorizedAccessException) { }
        }
    }
    public void Dispose()
    {
        lock (gate)
        {
            if (disposed) return;
            disposed = true;
            try { if (writer != null) writer.Dispose(); }
            catch (IOException) { }
            catch (UnauthorizedAccessException) { }
        }
    }
}

internal enum ServerState { Stopped, Starting, Running, Foreign }

internal sealed class DesktopServer : IDisposable
{
    private readonly Installation installation;
    private readonly DesktopLog log;
    private Process run;
    internal DesktopServer(Installation installation, DesktopLog log) { this.installation = installation; this.log = log; }

    internal void Start(CancellationToken cancellation)
    {
        cancellation.ThrowIfCancellationRequested();
        ServerState current = Probe();
        if (current == ServerState.Running) return;
        if (current == ServerState.Foreign) throw new InvalidOperationException("Another app is using Video Puller's local address (port " + installation.Port + "). Close the other app and try again.");
        if (run != null && run.HasExited) ReleaseRun();
        if (current == ServerState.Stopped && run == null)
        {
            HelperControl(new string[] { "reap", "--state", Path.Combine(installation.StateDirectory, "run", "desktop") }, cancellation);
            cancellation.ThrowIfCancellationRequested();
            run = Script("run", "desktop");
        }
        Stopwatch deadline = Stopwatch.StartNew();
        while (deadline.ElapsedMilliseconds < 90000)
        {
            cancellation.ThrowIfCancellationRequested();
            ServerState state = Probe();
            if (state == ServerState.Running) return;
            if (state == ServerState.Foreign) throw new InvalidOperationException("Video Puller's local address was taken by another app.");
            if (run != null && run.HasExited) throw new InvalidOperationException("Video Puller stopped before it was ready. Open the logs for details, then try Start again.");
            cancellation.WaitHandle.WaitOne(300);
        }
        throw new InvalidOperationException("Video Puller is taking longer than expected to start. Check that your video drive is connected and has free space, then try again.");
    }

    internal void Stop()
    {
        log.Write("Stopping this Video Puller installation.");
        Exception failure = null;
        try
        {
            using (Process stop = Script("stop", "desktop-control"))
            {
                if (!stop.WaitForExit(28000))
                {
                    stop.StandardInput.Close();
                    if (!stop.WaitForExit(3000)) throw new InvalidOperationException("Video Puller could not finish stopping. Try again or open the logs.");
                    throw new InvalidOperationException("Stopping Video Puller took too long. Try again or open the logs.");
                }
                if (stop.ExitCode != 0) failure = new InvalidOperationException("Video Puller could not finish stopping. Try again or open the logs.");
            }
        }
        catch (Exception exception) { failure = exception; }
        // Closing this lease stops only the tree started by this desktop.
        if (run != null)
        {
            try { run.StandardInput.Close(); } catch (IOException) { } catch (InvalidOperationException) { }
            if (!run.WaitForExit(6000)) throw new InvalidOperationException("The background process has not stopped yet. Try again in a moment.");
            ReleaseRun();
        }
        if (NativeDesktop.OwnedListener(installation) > 0)
            throw failure ?? new InvalidOperationException("Video Puller is still running. Try Stop again.");
        if (failure != null) throw failure;
    }

    internal ServerState Probe()
    {
        int ownership = NativeDesktop.OwnedListener(installation);
        if (ownership == 0) return ServerState.Stopped;
        if (ownership < 0) return ServerState.Foreign;
        try
        {
            Dictionary<string, object> health = Installation.Json(GetLocal("health", 65536));
            object status, database;
            if (health.TryGetValue("status", out status) && Object.Equals(status, "ok") &&
                health.TryGetValue("database", out database) && Object.Equals(database, "connected") &&
                NativeDesktop.OwnedListener(installation) == ownership) return ServerState.Running;
        }
        catch (WebException) { }
        catch (IOException) { }
        catch (InvalidOperationException) { }
        return ServerState.Starting;
    }

    internal string ExportSubscriptions()
    {
        int owner = NativeDesktop.OwnedListener(installation);
        if (Probe() != ServerState.Running) throw new InvalidOperationException("Start Video Puller before opening your subscriptions file.");
        string text = GetLocal("subscriptions/export.txt", 1024 * 1024);
        if (owner <= 0 || NativeDesktop.OwnedListener(installation) != owner)
            throw new InvalidOperationException("Video Puller restarted while the file was opened. Try again in a moment.");
        return text;
    }

    private string GetLocal(string path, int limit)
    {
        HttpWebRequest request = (HttpWebRequest)WebRequest.Create(installation.Dashboard + path);
        request.Proxy = null;
        request.AllowAutoRedirect = false;
        request.Timeout = 1500;
        request.ReadWriteTimeout = 1500;
        using (System.Threading.Timer deadline = new System.Threading.Timer(delegate { request.Abort(); }, null, 3000, Timeout.Infinite))
        using (HttpWebResponse response = (HttpWebResponse)request.GetResponse())
        {
            if (response.StatusCode != HttpStatusCode.OK) throw new InvalidOperationException("Video Puller isn't ready yet.");
            using (Stream stream = response.GetResponseStream())
            using (MemoryStream content = new MemoryStream())
            {
                byte[] buffer = new byte[4096];
                int count;
                while ((count = stream.Read(buffer, 0, buffer.Length)) != 0)
                {
                    if (content.Length + count > limit) throw new InvalidOperationException("Video Puller returned an unexpectedly large response.");
                    content.Write(buffer, 0, count);
                }
                return new UTF8Encoding(false, true).GetString(content.ToArray());
            }
        }
    }

    private Process Script(string command, string journal)
    {
        string powershell = Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.Windows), "System32", "WindowsPowerShell", "v1.0", "powershell.exe");
        return Helper(new string[] { "run", "--owner", Process.GetCurrentProcess().Id.ToString(CultureInfo.InvariantCulture),
            "--state", Path.Combine(installation.StateDirectory, "run", journal), "--quiet-ready", "--", powershell,
            "-NoLogo", "-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass", "-File", installation.Script, "-Command", command });
    }

    private void HelperControl(string[] arguments, CancellationToken cancellation)
    {
        using (Process process = Helper(arguments))
        {
            Stopwatch deadline = Stopwatch.StartNew();
            while (!process.WaitForExit(100))
            {
                if (cancellation.IsCancellationRequested || deadline.ElapsedMilliseconds >= 30000)
                {
                    // Control mode does not launch children; its process handle is
                    // the exact helper we started, never a name-based process match.
                    process.Kill();
                    cancellation.ThrowIfCancellationRequested();
                    throw new InvalidOperationException("The previous session is still stopping. Try again in a moment.");
                }
            }
            if (process.ExitCode != 0) throw new InvalidOperationException("The previous session could not be recovered. Open logs for details.");
        }
    }

    private Process Helper(string[] arguments)
    {
        ProcessStartInfo start = new ProcessStartInfo(installation.Helper, "--stdin-argv");
        start.UseShellExecute = false;
        start.CreateNoWindow = true;
        start.WindowStyle = ProcessWindowStyle.Hidden;
        start.WorkingDirectory = installation.Root;
        start.RedirectStandardInput = true;
        start.RedirectStandardOutput = true;
        start.RedirectStandardError = true;
        start.StandardOutputEncoding = Encoding.UTF8;
        start.StandardErrorEncoding = Encoding.UTF8;
        Process process = new Process();
        process.StartInfo = start;
        process.OutputDataReceived += delegate(object sender, DataReceivedEventArgs data) { log.Write(data.Data); };
        process.ErrorDataReceived += delegate(object sender, DataReceivedEventArgs data) { log.Write(data.Data); };
        try
        {
            if (!process.Start()) throw new InvalidOperationException("The background process could not start.");
            process.BeginOutputReadLine();
            process.BeginErrorReadLine();
            byte[] packet = ArgumentFrame(arguments);
            process.StandardInput.BaseStream.Write(packet, 0, packet.Length);
            process.StandardInput.BaseStream.Flush();
            return process;
        }
        catch
        {
            try { process.StandardInput.Close(); } catch (InvalidOperationException) { }
            process.Dispose();
            throw;
        }
    }

    internal static byte[] ArgumentFrame(string[] arguments)
    {
        if (arguments.Length == 0 || arguments.Length > 4096) throw new ArgumentException("Invalid process argument count.");
        using (MemoryStream payload = new MemoryStream())
        {
            using (BinaryWriter writer = new BinaryWriter(payload, Encoding.UTF8, true))
            {
                writer.Write((uint)arguments.Length);
                foreach (string argument in arguments)
                {
                    if (argument.IndexOf('\0') >= 0) throw new ArgumentException("Invalid process argument.");
                    byte[] value = Encoding.UTF8.GetBytes(argument);
                    writer.Write((uint)value.Length);
                    writer.Write(value);
                }
            }
            if (payload.Length > 1048576) throw new ArgumentException("Process arguments are too large.");
            using (MemoryStream frame = new MemoryStream())
            using (BinaryWriter writer = new BinaryWriter(frame))
            {
                writer.Write(new byte[] { (byte)'V', (byte)'P', (byte)'A', (byte)'1' });
                writer.Write((uint)payload.Length);
                writer.Write(payload.ToArray());
                return frame.ToArray();
            }
        }
    }

    private void ReleaseRun() { if (run != null) { run.Dispose(); run = null; } }
    public void Dispose()
    {
        if (run != null)
        {
            try { run.StandardInput.Close(); } catch (IOException) { } catch (InvalidOperationException) { }
            ReleaseRun();
        }
    }
}

internal static class NativeDesktop
{
    internal static string CanonicalPath(string path)
    {
        IntPtr handle = CreateFile(path, 0, 7, IntPtr.Zero, 3, 0x02000000, IntPtr.Zero);
        if (handle == new IntPtr(-1)) throw new Win32Exception(Marshal.GetLastWin32Error(), "The application folder could not be checked.");
        try
        {
            StringBuilder canonical = new StringBuilder(32768);
            uint length = GetFinalPathNameByHandle(handle, canonical, (uint)canonical.Capacity, 0);
            if (length == 0 || length >= canonical.Capacity)
                throw new Win32Exception(Marshal.GetLastWin32Error(), "The application folder could not be resolved.");
            string result = canonical.ToString();
            if (result.StartsWith(@"\\?\UNC\", StringComparison.OrdinalIgnoreCase)) result = @"\\" + result.Substring(8);
            else if (result.StartsWith(@"\\?\", StringComparison.Ordinal)) result = result.Substring(4);
            string root = Path.GetPathRoot(result);
            return result.Length > root.Length ? result.TrimEnd(Path.DirectorySeparatorChar) : result;
        }
        finally { CloseHandle(handle); }
    }

    internal static void CloseOwnedDialogs(IntPtr owner)
    {
        uint thread = GetCurrentThreadId();
        List<KeyValuePair<IntPtr, int>> dialogs = new List<KeyValuePair<IntPtr, int>>();
        EnumThreadWindows(thread, delegate(IntPtr window, IntPtr parameter)
        {
            int depth = OwnedDepth(window, owner);
            if (depth > 0) dialogs.Add(new KeyValuePair<IntPtr, int>(window, depth));
            return true;
        }, IntPtr.Zero);
        dialogs.Sort(delegate(KeyValuePair<IntPtr, int> left, KeyValuePair<IntPtr, int> right)
            { return right.Value.CompareTo(left.Value); });
        foreach (KeyValuePair<IntPtr, int> dialog in dialogs)
        {
            uint process;
            IntPtr window = dialog.Key;
            StringBuilder kind = new StringBuilder(32);
            if (GetWindowThreadProcessId(window, out process) != thread || OwnedDepth(window, owner) == 0 ||
                !IsWindowVisible(window) || !IsWindowEnabled(window)) continue;
            GetClassName(window, kind, kind.Capacity);
            if (kind.ToString() != "#32770") continue;

            // An overwrite confirmation belongs to the Save dialog, not the
            // panel. Decline it first; a later pass cancels the reenabled Save
            // dialog. Never invoke OK/Save/Yes while shutting down.
            bool canceled = false;
            foreach (int id in new int[] { 2, 7 }) // IDCANCEL, IDNO
            {
                IntPtr button = GetDlgItem(window, id);
                if (button == IntPtr.Zero || GetParent(button) != window ||
                    !IsWindowVisible(button) || !IsWindowEnabled(button)) continue;
                kind.Length = 0;
                GetClassName(button, kind, kind.Capacity);
                if (!String.Equals(kind.ToString(), "Button", StringComparison.OrdinalIgnoreCase)) continue;
                canceled = PostMessage(window, 0x0111, new IntPtr(id), button); // WM_COMMAND / BN_CLICKED
                if (canceled) break;
            }
            if (!canceled) PostMessage(window, 0x0010, IntPtr.Zero, IntPtr.Zero); // WM_CLOSE
        }
    }

    private static int OwnedDepth(IntPtr window, IntPtr owner)
    {
        if (window == owner) return 0;
        for (int depth = 1; depth <= 32; depth++)
        {
            window = GetWindow(window, 4); // GW_OWNER, not a child-control relationship
            if (window == IntPtr.Zero) return 0;
            if (window == owner) return depth;
        }
        return 0;
    }

    internal static int OwnedListener(Installation installation)
    {
        int listener = LoopbackListener(installation.Port);
        if (listener <= 0) return listener;
        if (!Directory.Exists(installation.ServerJournal)) return -1;
        IntPtr process = OpenProcess(0x101000, false, listener);
        if (process == IntPtr.Zero) return -1;
        try
        {
            string[] records = Directory.GetFiles(installation.ServerJournal, "*.winjob");
            if (records.Length > 1000) return -1;
            foreach (string path in records)
            {
                IntPtr job = IntPtr.Zero;
                try
                {
                    FileInfo info = new FileInfo(path);
                    if (!info.Exists || info.Length > 16384 || (info.Attributes & FileAttributes.ReparsePoint) != 0) continue;
                    string[] fields = File.ReadAllLines(path, Encoding.UTF8);
                    if (fields.Length != 8 || fields[0] != "v1" || !Regex.IsMatch(fields[1], "^[0-9a-f]{32}$") ||
                        Path.GetFileName(path) != fields[1] + ".winjob") continue;
                    int owner, host;
                    long ownerBorn, hostBorn;
                    if (!Int32.TryParse(fields[2], out owner) || !Int64.TryParse(fields[3], out ownerBorn) ||
                        !Int32.TryParse(fields[4], out host) || !Int64.TryParse(fields[5], out hostBorn)) continue;
                    string image = Encoding.UTF8.GetString(Convert.FromBase64String(fields[6]));
                    if (!String.Equals(Installation.FullPath(image), Installation.FullPath(installation.Helper), StringComparison.OrdinalIgnoreCase) ||
                        !Matches(owner, ownerBorn, null) || !Matches(host, hostBorn, image)) continue;
                    job = OpenJobObject(4, false, "Global\\VideoPullerJob-" + fields[1]);
                    bool inside;
                    if (job != IntPtr.Zero && IsProcessInJob(process, job, out inside) && inside && WaitForSingleObject(process, 0) == 258)
                        return listener;
                }
                catch (IOException) { }
                catch (FormatException) { }
                catch (ArgumentException) { }
                finally { if (job != IntPtr.Zero) CloseHandle(job); }
            }
            return -1;
        }
        finally { CloseHandle(process); }
    }

    private static bool Matches(int pid, long born, string image)
    {
        IntPtr process = OpenProcess(0x101000, false, pid);
        if (process == IntPtr.Zero) return false;
        try
        {
            long created, exit, kernel, user;
            if (WaitForSingleObject(process, 0) != 258 || !GetProcessTimes(process, out created, out exit, out kernel, out user) || created != born) return false;
            if (image == null) return true;
            StringBuilder executable = new StringBuilder(32768);
            uint length = (uint)executable.Capacity;
            return QueryFullProcessImageName(process, 0, executable, ref length) &&
                String.Equals(Installation.FullPath(executable.ToString()), Installation.FullPath(image), StringComparison.OrdinalIgnoreCase);
        }
        finally { CloseHandle(process); }
    }

    private static int LoopbackListener(int port)
    {
        uint size = 0;
        uint result = GetExtendedTcpTable(IntPtr.Zero, ref size, false, 2, 3, 0);
        for (int attempt = 0; attempt < 3 && result == 122; attempt++)
        {
            if (size < 4 || size > 16 * 1024 * 1024) return -1;
            IntPtr table = Marshal.AllocHGlobal(checked((int)size));
            try
            {
                uint capacity = size;
                result = GetExtendedTcpTable(table, ref size, false, 2, 3, 0);
                if (result == 122) continue;
                if (result != 0) throw new Win32Exception((int)result, "The local server address could not be checked.");
                int count = Marshal.ReadInt32(table);
                if (count < 0 || (long)count * 24 + 4 > capacity) return -1;
                int listener = 0;
                for (int index = 0; index < count; index++)
                {
                    IntPtr row = IntPtr.Add(table, 4 + index * 24);
                    uint address = unchecked((uint)Marshal.ReadInt32(row, 4));
                    uint wirePort = unchecked((uint)Marshal.ReadInt32(row, 8));
                    int localPort = (int)(((wirePort & 255) << 8) | ((wirePort >> 8) & 255));
                    if (localPort != port || (address != 0x0100007f && address != 0)) continue;
                    if (address != 0x0100007f || listener != 0) return -1;
                    listener = Marshal.ReadInt32(row, 20);
                }
                return listener;
            }
            finally { Marshal.FreeHGlobal(table); }
        }
        throw new InvalidOperationException("The local server address changed while it was checked. Try again.");
    }

    [DllImport("iphlpapi.dll")] private static extern uint GetExtendedTcpTable(IntPtr table, ref uint size, bool order, uint addressFamily, int tableClass, uint reserved);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern IntPtr OpenProcess(uint access, bool inherit, int pid);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool GetProcessTimes(IntPtr process, out long creation, out long exit, out long kernel, out long user);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)] private static extern bool QueryFullProcessImageName(IntPtr process, uint flags, StringBuilder image, ref uint size);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)] private static extern IntPtr OpenJobObject(uint access, bool inherit, string name);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool IsProcessInJob(IntPtr process, IntPtr job, out bool result);
    [DllImport("kernel32.dll")] private static extern uint WaitForSingleObject(IntPtr handle, uint milliseconds);
    [DllImport("kernel32.dll")] private static extern bool CloseHandle(IntPtr handle);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)] private static extern IntPtr CreateFile(string name, uint access, uint share, IntPtr security, uint disposition, uint flags, IntPtr template);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)] private static extern uint GetFinalPathNameByHandle(IntPtr handle, StringBuilder path, uint size, uint flags);
    [DllImport("kernel32.dll")] private static extern uint GetCurrentThreadId();
    private delegate bool WindowCallback(IntPtr window, IntPtr parameter);
    [DllImport("user32.dll")] private static extern bool EnumThreadWindows(uint thread, WindowCallback callback, IntPtr parameter);
    [DllImport("user32.dll")] private static extern IntPtr GetWindow(IntPtr window, uint command);
    [DllImport("user32.dll")] private static extern uint GetWindowThreadProcessId(IntPtr window, out uint process);
    [DllImport("user32.dll")] private static extern bool IsWindowVisible(IntPtr window);
    [DllImport("user32.dll")] private static extern bool IsWindowEnabled(IntPtr window);
    [DllImport("user32.dll")] private static extern IntPtr GetDlgItem(IntPtr dialog, int id);
    [DllImport("user32.dll")] private static extern IntPtr GetParent(IntPtr window);
    [DllImport("user32.dll", CharSet = CharSet.Unicode)] private static extern int GetClassName(IntPtr window, StringBuilder name, int maximum);
    [DllImport("user32.dll")] private static extern bool PostMessage(IntPtr window, uint message, IntPtr wparam, IntPtr lparam);
}

internal sealed class DesktopContext : ApplicationContext
{
    private readonly DesktopOptions options;
    private readonly Installation installation;
    private readonly DesktopServer server;
    private readonly DesktopLog log;
    private readonly ControlPanel panel;
    private readonly NotifyIcon tray;
    private readonly Icon icon;
    private readonly System.Windows.Forms.Timer poll;
    private readonly RegisteredWaitHandle openWait;
    private readonly RegisteredWaitHandle quitWait;
    private readonly ToolStripMenuItem statusItem, startItem, stopItem;
    private CancellationTokenSource starting;
    private Task operation;
    private bool busy, probing, quitting, openRequested, running;

    internal DesktopContext(DesktopOptions options, Installation installation, DesktopServer server, DesktopLog log,
        EventWaitHandle open, EventWaitHandle quit)
    {
        this.options = options; this.installation = installation; this.server = server; this.log = log;
        icon = ControlPanel.MakeIcon();
        panel = new ControlPanel(icon);
        IntPtr handle = panel.Handle;
        panel.OpenDashboard += delegate { BeginStart(true); };
        panel.OpenJellyfin += delegate { OpenAddress(installation.JellyfinUrl); };
        panel.Subscriptions += delegate { SubscriptionsFile(); };
        panel.OpenVideos += delegate { OpenFolder(Path.Combine(installation.MediaDirectory, "library")); };
        panel.OpenLogs += delegate { OpenLog(); };
        panel.ToggleServer += delegate { if (running) BeginStop(false); else BeginStart(false); };
        panel.FormClosing += delegate(object sender, FormClosingEventArgs args)
        {
            if (!quitting && args.CloseReason == CloseReason.UserClosing) { args.Cancel = true; panel.Hide(); }
            else if (args.CloseReason == CloseReason.WindowsShutDown || args.CloseReason == CloseReason.TaskManagerClosing)
            { quitting = true; server.Dispose(); ExitThread(); }
        };
        ContextMenuStrip menu = new ContextMenuStrip();
        statusItem = new ToolStripMenuItem("Starting…"); statusItem.Enabled = false; menu.Items.Add(statusItem);
        menu.Items.Add("Open Video Puller", null, delegate { BeginStart(true); });
        menu.Items.Add("Open Jellyfin", null, delegate { OpenAddress(installation.JellyfinUrl); });
        menu.Items.Add("Subscriptions file…", null, delegate { SubscriptionsFile(); });
        menu.Items.Add("Open video folder", null, delegate { OpenFolder(Path.Combine(installation.MediaDirectory, "library")); });
        menu.Items.Add(new ToolStripSeparator());
        startItem = new ToolStripMenuItem("Start", null, delegate { BeginStart(false); });
        stopItem = new ToolStripMenuItem("Stop", null, delegate { BeginStop(false); });
        menu.Items.Add(startItem); menu.Items.Add(stopItem);
        menu.Items.Add("View logs", null, delegate { OpenLog(); });
        menu.Items.Add("Show window", null, delegate { ShowPanel(); });
        menu.Items.Add(new ToolStripSeparator());
        menu.Items.Add("Quit Video Puller", null, delegate { BeginStop(true); });
        tray = new NotifyIcon(); tray.Icon = icon; tray.Text = "Video Puller — Starting"; tray.ContextMenuStrip = menu; tray.Visible = true;
        tray.DoubleClick += delegate { BeginStart(true); };
        openWait = ThreadPool.RegisterWaitForSingleObject(open, delegate { Post(delegate { BeginStart(true); }); }, null, Timeout.Infinite, false);
        quitWait = ThreadPool.RegisterWaitForSingleObject(quit, delegate { Post(delegate { BeginStop(true); }); }, null, Timeout.Infinite, false);
        poll = new System.Windows.Forms.Timer(); poll.Interval = 4000; poll.Tick += delegate { Poll(); }; poll.Start();
        SetState("Starting…", "The dashboard will open when it's ready.", false, true, "starting");
        // An explicit diagnostic capture also makes the real control window
        // visible, so native acceptance tests can exercise its actual buttons.
        if (!options.Background || options.CaptureDirectory != null) panel.Show();
        panel.BeginInvoke((Action)delegate { BeginStart(!options.Background); });
    }

    private void Post(Action action)
    {
        if (quitting || panel.IsDisposed) return;
        try { panel.BeginInvoke(action); } catch (InvalidOperationException) { }
    }

    private void BeginStart(bool openBrowser)
    {
        if (quitting) return;
        openRequested |= openBrowser;
        if (busy) return;
        busy = true;
        starting = new CancellationTokenSource();
        operation = StartCore(starting);
    }

    private async Task StartCore(CancellationTokenSource cancellation)
    {
        SetState("Starting…", "Getting your local library ready.", false, true, "starting");
        try
        {
            await Task.Run(delegate { server.Start(cancellation.Token); });
            if (quitting) return;
            SetState("Ready", "Manage your channels here, then enjoy your videos in Jellyfin.", true, false, "ready");
            if (openRequested)
            {
                openRequested = false;
                if (await Task.Run(delegate { return server.Probe(); }) != ServerState.Running)
                    throw new InvalidOperationException("Video Puller isn't ready to open yet. Try again in a moment.");
                if (!quitting && OpenAddress(installation.Dashboard)) panel.Hide();
            }
        }
        catch (OperationCanceledException) { }
        catch (Exception exception) { if (!quitting) Error(exception); }
        finally
        {
            if (!quitting) busy = false;
            if (Object.ReferenceEquals(starting, cancellation)) starting = null;
            cancellation.Dispose();
        }
    }

    private void BeginStop(bool quit)
    {
        if (quitting) return;
        if (busy && !quit) return;
        if (quit)
        {
            quitting = true;
            if (starting != null) starting.Cancel();
        }
        busy = true;
        operation = StopCore(operation, quit);
    }

    private async Task StopCore(Task previous, bool quit)
    {
        try
        {
            if (previous != null && !previous.IsCompleted)
            {
                if (quit)
                {
                    Stopwatch cancellation = Stopwatch.StartNew();
                    while (!previous.IsCompleted && cancellation.ElapsedMilliseconds < 7000)
                    {
                        NativeDesktop.CloseOwnedDialogs(panel.Handle);
                        await Task.WhenAny(previous, Task.Delay(100));
                    }
                    if (!previous.IsCompleted)
                    {
                        // Keep the original operation available for a later
                        // Quit attempt; the timed-out Stop task must not replace
                        // a still-open dialog's lifetime.
                        operation = previous;
                        throw new InvalidOperationException("Close the open file window, then choose Quit again.");
                    }
                }
                try { await previous; } catch (Exception) { }
            }
            SetState("Stopping…", "Finishing this session. Your library and subscriptions are kept.", false, true, "stopping");
            await Task.Run(delegate { server.Stop(); });
            SetState("Stopped", "Start Video Puller whenever you're ready. Your library is safe.", false, false, "stopped");
            if (quit) ExitThread();
        }
        catch (Exception exception) { quitting = false; Error(exception); }
        finally { busy = false; }
    }

    private async void Poll()
    {
        if (busy || probing || quitting || !running) return;
        probing = true;
        try
        {
            ServerState state = await Task.Run(delegate { return server.Probe(); });
            if (quitting || busy) return;
            if (state == ServerState.Stopped) { running = false; Error(new InvalidOperationException("Video Puller stopped. Check that your video drive is connected, then choose Start.")); }
            else if (state != ServerState.Running) { running = false; Error(new InvalidOperationException("Video Puller needs attention. Open the logs for details, or try restarting it.")); }
        }
        catch (Exception exception) { if (!quitting) Error(exception); }
        finally { probing = false; }
    }

    private void SubscriptionsFile()
    {
        if (busy || quitting) return;
        busy = true;
        starting = new CancellationTokenSource();
        operation = SubscriptionsCore(starting);
    }

    private async Task SubscriptionsCore(CancellationTokenSource cancellation)
    {
        try
        {
            bool saved = false;
            Exception failure = null;
            try
            {
                SetState("Opening subscriptions…", "Making an editable copy of your saved subscriptions.", running, true, "subscriptions");
                await Task.Run(delegate { server.Start(cancellation.Token); });
                if (quitting) return;
                string text = await Task.Run(delegate { return server.ExportSubscriptions(); });
                if (quitting) return;
                using (SaveFileDialog dialog = new SaveFileDialog())
                {
                    dialog.Title = "Save your subscriptions file";
                    dialog.Filter = "Text files (*.txt)|*.txt";
                    dialog.DefaultExt = "txt"; dialog.AddExtension = true; dialog.OverwritePrompt = false;
                    dialog.FileName = "subscriptions.txt";
                    dialog.InitialDirectory = Environment.GetFolderPath(Environment.SpecialFolder.MyDocuments);
                    if (dialog.ShowDialog(panel) == DialogResult.OK && !quitting)
                    {
                        string path = Installation.FullPath(dialog.FileName);
                        if (Installation.Within(path, installation.StateDirectory) || Installation.Within(path, installation.Root))
                            throw new InvalidOperationException("Choose a folder such as Documents for your editable copy. Video Puller's internal files are managed automatically.");
                        // Validate private paths before asking to replace a file.
                        // Own this prompt so Quit can decline its standard IDNO
                        // button without depending on shell-internal DirectUI.
                        bool overwrite = File.Exists(path);
                        if (quitting) return;
                        DialogResult choice = overwrite
                            ? MessageBox.Show(panel, "Replace this editable copy with your saved subscriptions?\n\n" + path,
                                "Replace subscriptions file?", MessageBoxButtons.YesNo, MessageBoxIcon.Warning, MessageBoxDefaultButton.Button2)
                            : DialogResult.Yes;
                        if (!quitting && choice == DialogResult.Yes)
                        {
                            // If a new file appeared after selection, fail safely
                            // instead of replacing it without explicit consent.
                            using (FileStream copy = new FileStream(path, overwrite ? FileMode.Create : FileMode.CreateNew, FileAccess.Write, FileShare.None))
                            using (StreamWriter writer = new StreamWriter(copy, new UTF8Encoding(false))) writer.Write(text);
                            saved = true;
                            log.Write("Saved subscriptions copy: " + path);
                            ProcessStartInfo notepad = new ProcessStartInfo(Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.Windows), "System32", "notepad.exe"));
                            notepad.Arguments = "\"" + path + "\"";
                            notepad.UseShellExecute = true;
                            Process.Start(notepad);
                            MessageBox.Show(panel, "Edit and save this copy, then choose ‘Import subscriptions.txt’ in Video Puller. Import adds channels to your saved list. Remove subscriptions from the dashboard.",
                                "Your subscriptions file", MessageBoxButtons.OK, MessageBoxIcon.Information);
                        }
                    }
                }
                if (!quitting) SetState("Ready", "Manage your channels here, then enjoy your videos in Jellyfin.", true, false, "ready");
            }
            catch (OperationCanceledException) { }
            catch (Exception exception) { failure = exception; }
            if (failure != null && !quitting) await SubscriptionsError(failure, saved);
        }
        finally
        {
            if (!quitting) busy = false;
            if (Object.ReferenceEquals(starting, cancellation)) starting = null;
            cancellation.Dispose();
        }
    }

    private async Task SubscriptionsError(Exception exception, bool saved)
    {
        ServerState state = ServerState.Starting;
        Exception probeFailure = null;
        try { state = await Task.Run(delegate { return server.Probe(); }); }
        catch (Exception failure) { probeFailure = failure; }
        if (quitting) return;
        if (probeFailure != null) { log.Write(probeFailure.ToString()); Error(exception); return; }
        if (state != ServerState.Running) { running = false; Error(exception); return; }

        log.Write(exception.ToString());
        SetState(saved ? "Ready — file saved" : "Ready — file not saved", exception.Message,
            true, false, "subscriptions-error");
        ShowPanel();
    }

    private void SetState(string title, string detail, bool ready, bool working, string capture)
    {
        running = ready;
        panel.UpdateState(title, detail, ready, working);
        statusItem.Text = title;
        tray.Text = "Video Puller — " + title;
        startItem.Enabled = !working && !ready;
        stopItem.Enabled = !working;
        if (options.CaptureDirectory != null)
        {
            try
            {
                Directory.CreateDirectory(options.CaptureDirectory);
                panel.SaveScreenshot(Path.Combine(options.CaptureDirectory, capture + ".png"));
            }
            catch (Exception exception) { log.Write("Window capture: " + exception.Message); }
        }
    }

    private void Error(Exception exception)
    {
        log.Write(exception.ToString());
        SetState("Needs attention", exception.Message, running, false, "error");
        if (!options.Background) ShowPanel();
        tray.ShowBalloonTip(6000, "Video Puller needs attention", "Choose ‘Show window’ in the tray menu for details.", ToolTipIcon.Warning);
    }
    private void ShowPanel() { panel.Show(); panel.WindowState = FormWindowState.Normal; panel.Activate(); }
    private void OpenLog()
    {
        try { Process.Start(new ProcessStartInfo("notepad.exe", "\"" + log.FilePath + "\"") { UseShellExecute = true }); }
        catch (Exception exception) { Error(exception); }
    }
    private void OpenFolder(string path)
    {
        try { if (!Directory.Exists(path)) throw new DirectoryNotFoundException("Your video folder isn't available. Check that the drive is connected."); Process.Start(new ProcessStartInfo(path) { UseShellExecute = true }); }
        catch (Exception exception) { Error(exception); }
    }
    private bool OpenAddress(string address)
    {
        try { Process.Start(new ProcessStartInfo(address) { UseShellExecute = true }); return true; }
        catch (Exception exception) { Error(exception); return false; }
    }
    protected override void ExitThreadCore()
    {
        quitting = true;
        poll.Stop();
        openWait.Unregister(null); quitWait.Unregister(null);
        tray.Visible = false;
        server.Dispose();
        panel.Close();
        base.ExitThreadCore();
    }
    protected override void Dispose(bool disposing)
    {
        if (disposing) { poll.Dispose(); tray.Dispose(); panel.Dispose(); icon.Dispose(); }
        base.Dispose(disposing);
    }
}

internal sealed class ControlPanel : Form
{
    internal event Action OpenDashboard, OpenJellyfin, Subscriptions, OpenVideos, OpenLogs, ToggleServer;
    private readonly Label status, detail;
    private readonly Button dashboard, jellyfin, subscriptions, videos;
    private readonly Button toggle;
    private readonly ProgressBar progress;
    private static readonly Color Accent = Color.FromArgb(13, 118, 110);

    internal ControlPanel(Icon icon)
    {
        Text = "Video Puller"; Icon = icon;
        ClientSize = new Size(500, 337);
        FormBorderStyle = FormBorderStyle.FixedDialog;
        MaximizeBox = false; MinimizeBox = true; StartPosition = FormStartPosition.CenterScreen;
        AutoScaleMode = AutoScaleMode.Dpi;
        BackColor = SystemColors.Window; ForeColor = SystemColors.WindowText;
        Font = new Font("Segoe UI", 9.5f);
        Label title = new Label(); title.Text = "Video Puller"; title.Font = new Font("Segoe UI", 20, FontStyle.Bold);
        title.SetBounds(26, 20, 420, 42); Controls.Add(title);
        Label subtitle = new Label(); subtitle.Text = "Your channels. Your local library."; subtitle.ForeColor = SystemColors.GrayText;
        subtitle.SetBounds(28, 65, 440, 24); Controls.Add(subtitle);
        status = new Label(); status.Font = new Font("Segoe UI", 11, FontStyle.Bold); status.ForeColor = Accent;
        status.SetBounds(28, 104, 440, 26); Controls.Add(status);
        detail = new Label(); detail.SetBounds(28, 133, 444, 45); Controls.Add(detail);
        progress = new ProgressBar(); progress.Style = ProgressBarStyle.Marquee; progress.MarqueeAnimationSpeed = 25;
        progress.SetBounds(28, 180, 444, 4); Controls.Add(progress);
        dashboard = ButtonAt("Open Video Puller", 28, 200, true, delegate { if (OpenDashboard != null) OpenDashboard(); });
        jellyfin = ButtonAt("Open Jellyfin", 258, 200, false, delegate { if (OpenJellyfin != null) OpenJellyfin(); });
        subscriptions = ButtonAt("Subscriptions file…", 28, 246, false, delegate { if (Subscriptions != null) Subscriptions(); });
        videos = ButtonAt("Video folder", 258, 246, false, delegate { if (OpenVideos != null) OpenVideos(); });
        LinkLabel logs = new LinkLabel(); logs.Text = "View logs"; logs.LinkColor = Accent; logs.SetBounds(28, 302, 80, 22);
        logs.LinkClicked += delegate { if (OpenLogs != null) OpenLogs(); }; Controls.Add(logs);
        toggle = new Button(); toggle.Text = "Stop"; toggle.ForeColor = Accent; toggle.SetBounds(395, 296, 77, 30);
        toggle.FlatStyle = FlatStyle.Flat; toggle.FlatAppearance.BorderSize = 0; toggle.TextAlign = ContentAlignment.MiddleRight;
        toggle.Click += delegate { if (ToggleServer != null) ToggleServer(); }; Controls.Add(toggle);
        Label hint = new Label(); hint.Text = "Close this window to keep running in the tray."; hint.Font = new Font("Segoe UI", 8);
        hint.ForeColor = SystemColors.GrayText; hint.TextAlign = ContentAlignment.TopCenter; hint.SetBounds(101, 304, 294, 20); Controls.Add(hint);
    }
    private Button ButtonAt(string text, int x, int y, bool primary, Action click)
    {
        Button button = new Button(); button.Text = text; button.SetBounds(x, y, 214, 36);
        button.FlatStyle = FlatStyle.Flat; button.FlatAppearance.BorderSize = 1;
        button.FlatAppearance.BorderColor = primary ? Accent : SystemColors.ControlLight;
        button.BackColor = primary ? Accent : SystemColors.Window;
        button.ForeColor = primary ? Color.White : SystemColors.WindowText;
        button.Click += delegate { click(); }; Controls.Add(button); return button;
    }
    internal void UpdateState(string title, string explanation, bool ready, bool working)
    {
        status.Text = title; detail.Text = explanation;
        progress.Visible = working;
        dashboard.Enabled = !working;
        subscriptions.Enabled = !working;
        jellyfin.Enabled = true; videos.Enabled = true;
        toggle.Enabled = !working; toggle.Text = ready ? "Stop" : "Start";
    }
    internal void SaveScreenshot(string path)
    {
        PerformLayout();
        using (Bitmap image = new Bitmap(Width, Height)) { DrawToBitmap(image, new Rectangle(0, 0, Width, Height)); image.Save(path, System.Drawing.Imaging.ImageFormat.Png); }
    }
    internal static Icon MakeIcon()
    {
        using (Bitmap bitmap = new Bitmap(32, 32))
        using (Graphics graphics = Graphics.FromImage(bitmap))
        {
            graphics.SmoothingMode = SmoothingMode.AntiAlias;
            using (Brush brush = new SolidBrush(Accent)) graphics.FillEllipse(brush, 1, 1, 30, 30);
            graphics.FillPolygon(Brushes.White, new Point[] { new Point(13, 9), new Point(13, 23), new Point(24, 16) });
            IntPtr handle = bitmap.GetHicon();
            try { return (Icon)Icon.FromHandle(handle).Clone(); }
            finally { DestroyIcon(handle); }
        }
    }
    [DllImport("user32.dll")] private static extern bool DestroyIcon(IntPtr handle);
}
