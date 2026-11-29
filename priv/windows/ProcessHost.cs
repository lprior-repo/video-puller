using System;
using System.ComponentModel;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Runtime.InteropServices;
using System.Security.Cryptography;
using System.Text;
using System.Threading;

// Windows 10 / Server 2016 or later. Compile with the inbox Framework 4.x csc.
// No shell participates in launching a command. The job is assigned atomically
// during CreateProcess, so a host crash cannot leave an uncontained child.
internal static class ProcessHost
{
    private const uint QueryProcess = 0x1000;
    private const uint Synchronize = 0x100000;
    private const uint TerminateProcessAccess = 1;
    private const uint WaitObject0 = 0;
    private const uint WaitTimeout = 258;
    private const uint Infinite = 0xffffffff;
    private const uint CancelExit = 130;
    private const int CleanupMilliseconds = 10000;
    private static Stopwatch controlClock;
    private static Stream argumentInput;

    private sealed class Options
    {
        internal string Mode;
        internal string State;
        internal int Owner;
        internal string Id;
        internal bool MonitorInput = true;
        internal bool Ready = true;
        internal string[] Command = new string[0];
    }

    private sealed class Record
    {
        internal string Id;
        internal int Owner;
        internal long OwnerBorn;
        internal int Host;
        internal long HostBorn;
        internal string Image;
        internal string CommandHash;
        internal string JobName { get { return "Global\\VideoPullerJob-" + Id; } }
    }

    private static int Main(string[] arguments)
    {
        try
        {
            Console.OutputEncoding = new UTF8Encoding(false);
            if (arguments.Length == 1 && arguments[0] == "--stdin-argv")
            {
                argumentInput = Console.OpenStandardInput();
                arguments = ReadArgumentFrame(argumentInput);
            }
            Options options = Parse(arguments);
            if (Environment.OSVersion.Platform != PlatformID.Win32NT)
                throw new InvalidOperationException("the process host requires Windows");
            options.State = Path.GetFullPath(options.State);
            Directory.CreateDirectory(options.State);
            if ((File.GetAttributes(options.State) & FileAttributes.ReparsePoint) != 0)
                throw new InvalidOperationException("the process journal cannot be a reparse point");
            if (options.Mode == "run") return Run(options);
            controlClock = Stopwatch.StartNew();
            using (FileStream gate = AcquireGate(options.State))
            {
                if (options.Mode == "stop")
                {
                    string path = RecordPath(options.State, options.Id);
                    if (File.Exists(path)) StopRecord(path, ReadRecord(path));
                    return 0;
                }
                string[] paths = Directory.GetFiles(options.State, "*.winjob");
                if (paths.Length > 10000)
                    throw new InvalidOperationException("too many process journal entries");
                int stopped = 0;
                foreach (string path in paths)
                {
                    CleanupBudget();
                    Record record;
                    try { record = ReadRecord(path); }
                    catch (FileNotFoundException) { continue; }
                    bool selected = options.Mode == "stop-all";
                    if (selected && options.Owner != 0)
                        selected = record.Owner == options.Owner && OwnerMatches(record);
                    if (options.Mode == "reap")
                        selected = !OwnerMatches(record) || !HostMatches(record);
                    if (selected)
                    {
                        StopRecord(path, record);
                        stopped++;
                    }
                }
                if (options.Mode == "reap") Console.WriteLine(stopped.ToString(CultureInfo.InvariantCulture));
                return 0;
            }
        }
        catch (Exception exception)
        {
            // Do not print argv: downloader arguments can include credentials.
            Console.Error.WriteLine("video-puller process host: " + exception.Message);
            return 125;
        }
    }

    private static string[] ReadArgumentFrame(Stream input)
    {
        byte[] header = ReadExactly(input, 8);
        if (header[0] != 'V' || header[1] != 'P' || header[2] != 'A' || header[3] != '1')
            throw new InvalidOperationException("invalid process argument frame");
        uint length = ReadUInt32(header, 4);
        if (length < 4 || length > 1048576)
            throw new InvalidOperationException("process argument frame exceeds its limit");
        byte[] payload = ReadExactly(input, checked((int)length));
        uint count = ReadUInt32(payload, 0);
        if (count == 0 || count > 4096)
            throw new InvalidOperationException("invalid process argument count");
        string[] arguments = new string[count];
        int offset = 4;
        UTF8Encoding utf8 = new UTF8Encoding(false, true);
        for (int index = 0; index < arguments.Length; index++)
        {
            if (payload.Length - offset < 4)
                throw new InvalidOperationException("truncated process argument frame");
            uint size = ReadUInt32(payload, offset);
            offset += 4;
            if (size > payload.Length - offset)
                throw new InvalidOperationException("invalid process argument length");
            arguments[index] = utf8.GetString(payload, offset, (int)size);
            if (arguments[index].IndexOf('\0') >= 0)
                throw new InvalidOperationException("NUL in process argument frame");
            offset += (int)size;
        }
        if (offset != payload.Length)
            throw new InvalidOperationException("extra data in process argument frame");
        return arguments;
    }

    private static byte[] ReadExactly(Stream input, int length)
    {
        byte[] result = new byte[length];
        int offset = 0;
        while (offset < result.Length)
        {
            int received = input.Read(result, offset, result.Length - offset);
            if (received == 0) throw new EndOfStreamException("process argument pipe closed before the complete frame");
            offset += received;
        }
        return result;
    }

    private static uint ReadUInt32(byte[] bytes, int offset)
    {
        return (uint)bytes[offset] | ((uint)bytes[offset + 1] << 8) |
            ((uint)bytes[offset + 2] << 16) | ((uint)bytes[offset + 3] << 24);
    }

    private static Options Parse(string[] arguments)
    {
        if (arguments.Length == 0) throw new ArgumentException("a command is required");
        Options result = new Options();
        result.Mode = arguments[0];
        if (result.Mode != "run" && result.Mode != "stop" && result.Mode != "stop-all" && result.Mode != "reap")
            throw new ArgumentException("unknown process-host command");
        for (int index = 1; index < arguments.Length; index++)
        {
            string argument = arguments[index];
            if (argument == "--")
            {
                result.Command = new string[arguments.Length - index - 1];
                Array.Copy(arguments, index + 1, result.Command, 0, result.Command.Length);
                break;
            }
            if (argument == "--no-stdin-monitor") result.MonitorInput = false;
            else if (argument == "--quiet-ready") result.Ready = false;
            else
            {
                if (++index >= arguments.Length) throw new ArgumentException("missing process-host option value");
                if (argument == "--state") result.State = arguments[index];
                else if (argument == "--owner") result.Owner = ParsePid(arguments[index]);
                else if (argument == "--id") result.Id = ValidateId(arguments[index]);
                else throw new ArgumentException("unknown process-host option");
            }
        }
        if (String.IsNullOrWhiteSpace(result.State)) throw new ArgumentException("--state is required");
        if (result.Mode == "run" && (result.Owner == 0 || result.Command.Length == 0))
            throw new ArgumentException("run requires --owner and an executable after --");
        if (result.Mode == "stop" && result.Id == null) throw new ArgumentException("stop requires --id");
        if (result.Mode != "run" && result.Command.Length != 0) throw new ArgumentException("unexpected child command");
        return result;
    }

    private static int Run(Options options)
    {
        IntPtr owner = OpenExistingProcess(options.Owner, QueryProcess | Synchronize);
        if (owner == IntPtr.Zero) throw new InvalidOperationException("owner process is no longer running");
        IntPtr job = IntPtr.Zero;
        PROCESS_INFORMATION child = new PROCESS_INFORMATION();
        string journal = null;
        bool cleaned = false;
        ManualResetEvent cancelled = new ManualResetEvent(false);
        if (options.MonitorInput)
        {
            Thread input = new Thread(delegate()
            {
                try { (argumentInput ?? Console.OpenStandardInput()).ReadByte(); }
                catch (IOException) { }
                finally { cancelled.Set(); }
            });
            input.IsBackground = true;
            input.Start();
        }
        try
        {
            using (FileStream gate = AcquireGate(options.State))
            {
                RequireOwner(owner, cancelled);
                Record record = new Record();
                record.Id = Guid.NewGuid().ToString("N");
                record.Owner = options.Owner;
                record.OwnerBorn = CreationTime(owner);
                record.Host = checked((int)GetCurrentProcessId());
                record.HostBorn = CreationTime(GetCurrentProcess());
                if (record.OwnerBorn > record.HostBorn)
                    throw new InvalidOperationException("owner process id was reused before launch");
                record.Image = ProcessImage(GetCurrentProcess());
                record.CommandHash = HashCommand(options.Command);
                job = CreateJobObject(IntPtr.Zero, record.JobName);
                int jobError = Marshal.GetLastWin32Error();
                if (job == IntPtr.Zero) throw new Win32Exception(jobError, "cannot create download job");
                if (jobError == 183)
                {
                    Close(job);
                    job = IntPtr.Zero;
                    throw new InvalidOperationException("download job name already exists");
                }
                JOBOBJECT_EXTENDED_LIMIT_INFORMATION limits = new JOBOBJECT_EXTENDED_LIMIT_INFORMATION();
                limits.BasicLimitInformation.LimitFlags = 0x2000; // KILL_ON_JOB_CLOSE; no breakaway.
                Check(SetInformationJobObject(job, 9, ref limits,
                    (uint)Marshal.SizeOf(typeof(JOBOBJECT_EXTENDED_LIMIT_INFORMATION))), "cannot constrain download job");
                journal = RecordPath(options.State, record.Id);
                WriteRecord(journal, record);
                if (options.Ready)
                {
                    Console.WriteLine("VP_PROCESS_V1 " + record.Id);
                    Console.Out.Flush();
                }
                RequireOwner(owner, cancelled);
                child = LaunchInJob(job, options.Command);
                RequireOwner(owner, cancelled);
                if (ResumeThread(child.hThread) == 0xffffffff)
                    throw new Win32Exception(Marshal.GetLastWin32Error(), "cannot resume download process");
            }
            IntPtr[] waits = { child.hProcess, owner, cancelled.SafeWaitHandle.DangerousGetHandle() };
            uint signalled = WaitForMultipleObjects((uint)waits.Length, waits, false, Infinite);
            uint exitCode = CancelExit;
            if (signalled == WaitObject0)
                Check(GetExitCodeProcess(child.hProcess, out exitCode), "cannot obtain download exit status");
            else if (signalled != WaitObject0 + 1 && signalled != WaitObject0 + 2)
                throw new Win32Exception(Marshal.GetLastWin32Error(), "cannot monitor download process");
            StopJob(job);
            cleaned = true;
            return unchecked((int)exitCode);
        }
        finally
        {
            try
            {
                if (job != IntPtr.Zero && !cleaned) { StopJob(job); cleaned = true; }
            }
            finally
            {
                Close(child.hThread);
                Close(child.hProcess);
                Close(job);
                Close(owner);
                if (cleaned && journal != null) DeleteRecord(journal);
                // The input monitor can still be blocked on its pipe. It is a
                // background thread; leave its event alive until process exit.
            }
        }
    }

    private static void RequireOwner(IntPtr owner, ManualResetEvent cancelled)
    {
        if (WaitForSingleObject(owner, 0) != WaitTimeout || cancelled.WaitOne(0))
            throw new InvalidOperationException("download owner disconnected before launch");
    }

    private static PROCESS_INFORMATION LaunchInJob(IntPtr job, string[] arguments)
    {
        string executable = Path.GetFullPath(arguments[0]);
        string extension = Path.GetExtension(executable);
        if (!File.Exists(executable) ||
            (!extension.Equals(".exe", StringComparison.OrdinalIgnoreCase) && !extension.Equals(".com", StringComparison.OrdinalIgnoreCase)))
            throw new InvalidOperationException("child must be an existing native executable");
        string[] command = (string[])arguments.Clone();
        command[0] = executable;
        StringBuilder commandLine = new StringBuilder();
        foreach (string argument in command)
        {
            if (commandLine.Length != 0) commandLine.Append(' ');
            commandLine.Append(QuoteArgument(argument));
        }
        if (commandLine.Length >= 32767) throw new ArgumentException("child command line is too long");

        IntPtr attributes = IntPtr.Zero;
        IntPtr jobs = IntPtr.Zero;
        IntPtr inherited = IntPtr.Zero;
        IntPtr stdin = IntPtr.Zero;
        IntPtr stdout = IntPtr.Zero;
        IntPtr stderr = IntPtr.Zero;
        bool initialized = false;
        try
        {
            SECURITY_ATTRIBUTES security = new SECURITY_ATTRIBUTES();
            security.nLength = Marshal.SizeOf(typeof(SECURITY_ATTRIBUTES));
            security.bInheritHandle = true;
            stdin = CreateFile("NUL", 0x80000000, 3, ref security, 3, 0, IntPtr.Zero);
            if (stdin == new IntPtr(-1)) { stdin = IntPtr.Zero; throw new Win32Exception(Marshal.GetLastWin32Error(), "cannot create child input"); }
            stdout = Duplicate(GetStdHandle(-11));
            stderr = Duplicate(GetStdHandle(-12));
            IntPtr bytes = IntPtr.Zero;
            InitializeProcThreadAttributeList(IntPtr.Zero, 2, 0, ref bytes);
            if (bytes.ToInt64() <= 0 || bytes.ToInt64() > 1048576)
                throw new InvalidOperationException("invalid process attribute size");
            attributes = Marshal.AllocHGlobal(bytes);
            Check(InitializeProcThreadAttributeList(attributes, 2, 0, ref bytes), "cannot initialize process containment");
            initialized = true;
            jobs = Marshal.AllocHGlobal(IntPtr.Size);
            Marshal.WriteIntPtr(jobs, job);
            // PROC_THREAD_ATTRIBUTE_JOB_LIST performs assignment in CreateProcess,
            // unlike CreateProcess + AssignProcessToJobObject (which has a race).
            Check(UpdateProcThreadAttribute(attributes, 0, new UIntPtr(0x0002000d), jobs,
                new IntPtr(IntPtr.Size), IntPtr.Zero, IntPtr.Zero), "Windows 10 or later is required for atomic job containment");
            inherited = Marshal.AllocHGlobal(IntPtr.Size * 3);
            Marshal.WriteIntPtr(inherited, 0, stdin);
            Marshal.WriteIntPtr(inherited, IntPtr.Size, stdout);
            Marshal.WriteIntPtr(inherited, IntPtr.Size * 2, stderr);
            Check(UpdateProcThreadAttribute(attributes, 0, new UIntPtr(0x00020002), inherited,
                new IntPtr(IntPtr.Size * 3), IntPtr.Zero, IntPtr.Zero), "cannot constrain inherited handles");
            STARTUPINFOEX startup = new STARTUPINFOEX();
            startup.StartupInfo.cb = Marshal.SizeOf(typeof(STARTUPINFOEX));
            startup.StartupInfo.dwFlags = 0x100;
            startup.StartupInfo.hStdInput = stdin;
            startup.StartupInfo.hStdOutput = stdout;
            startup.StartupInfo.hStdError = stderr;
            startup.lpAttributeList = attributes;
            PROCESS_INFORMATION process;
            Check(CreateProcess(executable, commandLine, IntPtr.Zero, IntPtr.Zero, true,
                0x00080000 | 0x00000400 | 0x00000004 | 0x08000000, IntPtr.Zero, null, ref startup, out process),
                "cannot launch child in its job");
            return process;
        }
        finally
        {
            if (initialized) DeleteProcThreadAttributeList(attributes);
            if (attributes != IntPtr.Zero) Marshal.FreeHGlobal(attributes);
            if (jobs != IntPtr.Zero) Marshal.FreeHGlobal(jobs);
            if (inherited != IntPtr.Zero) Marshal.FreeHGlobal(inherited);
            Close(stdin); Close(stdout); Close(stderr);
        }
    }

    private static string QuoteArgument(string value)
    {
        if (value.IndexOf('\0') >= 0) throw new ArgumentException("NUL in process argument");
        StringBuilder result = new StringBuilder("\"");
        int backslashes = 0;
        foreach (char character in value)
        {
            if (character == '\\') { backslashes++; continue; }
            result.Append('\\', character == '"' ? backslashes * 2 + 1 : backslashes);
            result.Append(character);
            backslashes = 0;
        }
        result.Append('\\', backslashes * 2);
        result.Append('"');
        return result.ToString();
    }

    private static FileStream AcquireGate(string state)
    {
        string path = Path.Combine(state, "gate.lock");
        Stopwatch deadline = Stopwatch.StartNew();
        while (true)
        {
            try { return new FileStream(path, FileMode.OpenOrCreate, FileAccess.ReadWrite, FileShare.None); }
            catch (IOException exception)
            {
                int error = exception.HResult & 0xffff;
                if ((error != 32 && error != 33) || deadline.ElapsedMilliseconds >= CleanupMilliseconds) throw;
                Thread.Sleep(25);
            }
        }
    }

    private static void WriteRecord(string path, Record record)
    {
        string text = String.Join("\n", new string[] {
            "v1", record.Id, record.Owner.ToString(CultureInfo.InvariantCulture), record.OwnerBorn.ToString(CultureInfo.InvariantCulture),
            record.Host.ToString(CultureInfo.InvariantCulture), record.HostBorn.ToString(CultureInfo.InvariantCulture),
            Convert.ToBase64String(Encoding.UTF8.GetBytes(record.Image)), record.CommandHash
        }) + "\n";
        string temporary = path + ".partial";
        byte[] bytes = Encoding.UTF8.GetBytes(text);
        using (FileStream stream = new FileStream(temporary, FileMode.CreateNew, FileAccess.Write, FileShare.None, 4096, FileOptions.WriteThrough))
        {
            stream.Write(bytes, 0, bytes.Length);
            stream.Flush(true);
        }
        File.Move(temporary, path);
    }

    private static Record ReadRecord(string path)
    {
        FileInfo file = new FileInfo(path);
        if (!file.Exists) throw new FileNotFoundException("process journal entry disappeared", path);
        if ((file.Attributes & FileAttributes.ReparsePoint) != 0 || file.Length <= 0 || file.Length > 16384)
            throw new InvalidOperationException("unsafe process journal entry");
        string[] lines = File.ReadAllLines(path, Encoding.UTF8);
        if (lines.Length != 8 || lines[0] != "v1") throw new InvalidOperationException("invalid process journal entry");
        Record record = new Record();
        record.Id = ValidateId(lines[1]);
        if (Path.GetFileName(path) != record.Id + ".winjob") throw new InvalidOperationException("process journal identity mismatch");
        record.Owner = ParsePid(lines[2]);
        record.OwnerBorn = ParseBorn(lines[3]);
        record.Host = ParsePid(lines[4]);
        record.HostBorn = ParseBorn(lines[5]);
        record.Image = Path.GetFullPath(Encoding.UTF8.GetString(Convert.FromBase64String(lines[6])));
        record.CommandHash = lines[7];
        if (record.CommandHash.Length != 64 || !LowerHex(record.CommandHash)) throw new InvalidOperationException("invalid command fingerprint");
        return record;
    }

    private static void StopRecord(string path, Record record)
    {
        // Take the job handle before terminating its host. This lets us verify
        // that all descendants have exited, even if another host is restarting.
        IntPtr job = OpenJobObject(4 | 8, false, record.JobName);
        int jobError = Marshal.GetLastWin32Error();
        if (job == IntPtr.Zero && jobError != 2) throw new Win32Exception(jobError, "cannot inspect recorded download job");
        IntPtr host = IntPtr.Zero;
        try
        {
            host = OpenExistingProcess(record.Host, QueryProcess | Synchronize | TerminateProcessAccess);
            if (host != IntPtr.Zero && WaitForSingleObject(host, 0) == WaitTimeout && CreationTime(host) == record.HostBorn &&
                String.Equals(ProcessImage(host), record.Image, StringComparison.OrdinalIgnoreCase))
            {
                if (!TerminateProcess(host, CancelExit) && WaitForSingleObject(host, 0) != WaitObject0)
                    throw new Win32Exception(Marshal.GetLastWin32Error(), "cannot stop verified process host");
                if (WaitForSingleObject(host, (uint)CleanupBudget()) != WaitObject0)
                    throw new InvalidOperationException("process host did not exit before cleanup deadline");
            }
            if (job != IntPtr.Zero) StopJob(job);
            DeleteRecord(path);
        }
        finally { Close(host); Close(job); }
    }

    private static void StopJob(IntPtr job)
    {
        Check(TerminateJobObject(job, CancelExit), "cannot terminate download job");
        Stopwatch deadline = Stopwatch.StartNew();
        int budget = CleanupBudget();
        while (true)
        {
            JOBOBJECT_BASIC_ACCOUNTING_INFORMATION accounting;
            Check(QueryInformationJobObject(job, 1, out accounting,
                (uint)Marshal.SizeOf(typeof(JOBOBJECT_BASIC_ACCOUNTING_INFORMATION)), IntPtr.Zero), "cannot verify download job cleanup");
            if (accounting.ActiveProcesses == 0) return;
            if (deadline.ElapsedMilliseconds >= budget)
                throw new InvalidOperationException("download descendants did not exit before cleanup deadline");
            Thread.Sleep(10);
        }
    }

    private static bool OwnerMatches(Record record)
    {
        IntPtr owner = OpenExistingProcess(record.Owner, QueryProcess | Synchronize);
        if (owner == IntPtr.Zero) return false;
        try { return CreationTime(owner) == record.OwnerBorn && WaitForSingleObject(owner, 0) == WaitTimeout; }
        finally { Close(owner); }
    }

    private static int CleanupBudget()
    {
        if (controlClock == null) return CleanupMilliseconds;
        long remaining = 25000 - controlClock.ElapsedMilliseconds;
        if (remaining <= 0) throw new InvalidOperationException("process recovery deadline exceeded");
        return (int)Math.Min(CleanupMilliseconds, remaining);
    }

    private static bool HostMatches(Record record)
    {
        IntPtr host = OpenExistingProcess(record.Host, QueryProcess | Synchronize);
        if (host == IntPtr.Zero) return false;
        try { return CreationTime(host) == record.HostBorn && WaitForSingleObject(host, 0) == WaitTimeout &&
            String.Equals(ProcessImage(host), record.Image, StringComparison.OrdinalIgnoreCase); }
        finally { Close(host); }
    }

    private static IntPtr OpenExistingProcess(int pid, uint access)
    {
        IntPtr handle = OpenProcess(access, false, pid);
        int error = Marshal.GetLastWin32Error();
        if (handle == IntPtr.Zero && error != 87 && error != 1168)
            throw new Win32Exception(error, "cannot verify process identity");
        return handle;
    }

    private static long CreationTime(IntPtr process)
    {
        long creation, exit, kernel, user;
        Check(GetProcessTimes(process, out creation, out exit, out kernel, out user), "cannot read process creation time");
        return creation;
    }

    private static string ProcessImage(IntPtr process)
    {
        StringBuilder path = new StringBuilder(32768);
        uint size = (uint)path.Capacity;
        Check(QueryFullProcessImageName(process, 0, path, ref size), "cannot verify process executable");
        return Path.GetFullPath(path.ToString());
    }

    private static string HashCommand(string[] command)
    {
        using (SHA256 hash = SHA256.Create())
            return BitConverter.ToString(hash.ComputeHash(Encoding.UTF8.GetBytes(String.Join("\0", command)))).Replace("-", "").ToLowerInvariant();
    }

    private static string RecordPath(string state, string id) { return Path.Combine(state, ValidateId(id) + ".winjob"); }
    private static string ValidateId(string id)
    {
        if (id == null || id.Length != 32 || !LowerHex(id)) throw new ArgumentException("invalid process-host identity");
        return id;
    }
    private static bool LowerHex(string value)
    {
        foreach (char c in value) if (!((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))) return false;
        return true;
    }
    private static int ParsePid(string text)
    {
        int value;
        if (!Int32.TryParse(text, NumberStyles.None, CultureInfo.InvariantCulture, out value) || value <= 1)
            throw new ArgumentException("invalid process id");
        return value;
    }
    private static long ParseBorn(string text)
    {
        long value;
        if (!Int64.TryParse(text, NumberStyles.None, CultureInfo.InvariantCulture, out value) || value <= 0)
            throw new InvalidOperationException("invalid process creation fingerprint");
        return value;
    }
    private static void DeleteRecord(string path)
    {
        try { File.Delete(path); }
        catch (FileNotFoundException) { }
    }
    private static IntPtr Duplicate(IntPtr handle)
    {
        IntPtr duplicate;
        Check(DuplicateHandle(GetCurrentProcess(), handle, GetCurrentProcess(), out duplicate, 0, true, 2), "cannot inherit child output");
        return duplicate;
    }
    private static void Check(bool success, string message)
    {
        if (!success) throw new Win32Exception(Marshal.GetLastWin32Error(), message);
    }
    private static void Close(IntPtr handle) { if (handle != IntPtr.Zero && handle != new IntPtr(-1)) CloseHandle(handle); }

    [StructLayout(LayoutKind.Sequential)] private struct SECURITY_ATTRIBUTES { internal int nLength; internal IntPtr lpSecurityDescriptor; [MarshalAs(UnmanagedType.Bool)] internal bool bInheritHandle; }
    [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)] private struct STARTUPINFO
    {
        internal int cb; internal string lpReserved, lpDesktop, lpTitle;
        internal uint dwX, dwY, dwXSize, dwYSize, dwXCountChars, dwYCountChars, dwFillAttribute, dwFlags;
        internal ushort wShowWindow, cbReserved2; internal IntPtr lpReserved2, hStdInput, hStdOutput, hStdError;
    }
    [StructLayout(LayoutKind.Sequential)] private struct STARTUPINFOEX { internal STARTUPINFO StartupInfo; internal IntPtr lpAttributeList; }
    [StructLayout(LayoutKind.Sequential)] private struct PROCESS_INFORMATION { internal IntPtr hProcess, hThread; internal uint dwProcessId, dwThreadId; }
    [StructLayout(LayoutKind.Sequential)] private struct JOBOBJECT_BASIC_LIMIT_INFORMATION
    {
        internal long PerProcessUserTimeLimit, PerJobUserTimeLimit; internal uint LimitFlags;
        internal UIntPtr MinimumWorkingSetSize, MaximumWorkingSetSize; internal uint ActiveProcessLimit;
        internal UIntPtr Affinity; internal uint PriorityClass, SchedulingClass;
    }
    [StructLayout(LayoutKind.Sequential)] private struct IO_COUNTERS { internal ulong ReadOperationCount, WriteOperationCount, OtherOperationCount, ReadTransferCount, WriteTransferCount, OtherTransferCount; }
    [StructLayout(LayoutKind.Sequential)] private struct JOBOBJECT_EXTENDED_LIMIT_INFORMATION
    {
        internal JOBOBJECT_BASIC_LIMIT_INFORMATION BasicLimitInformation; internal IO_COUNTERS IoInfo;
        internal UIntPtr ProcessMemoryLimit, JobMemoryLimit, PeakProcessMemoryUsed, PeakJobMemoryUsed;
    }
    [StructLayout(LayoutKind.Sequential)] private struct JOBOBJECT_BASIC_ACCOUNTING_INFORMATION
    {
        internal long TotalUserTime, TotalKernelTime, ThisPeriodTotalUserTime, ThisPeriodTotalKernelTime;
        internal uint TotalPageFaultCount, TotalProcesses, ActiveProcesses, TotalTerminatedProcesses;
    }

    [DllImport("kernel32.dll", SetLastError = true, CharSet = CharSet.Unicode)] private static extern IntPtr CreateJobObject(IntPtr security, string name);
    [DllImport("kernel32.dll", SetLastError = true, CharSet = CharSet.Unicode)] private static extern IntPtr OpenJobObject(uint access, bool inherit, string name);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool SetInformationJobObject(IntPtr job, int kind, ref JOBOBJECT_EXTENDED_LIMIT_INFORMATION information, uint size);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool QueryInformationJobObject(IntPtr job, int kind, out JOBOBJECT_BASIC_ACCOUNTING_INFORMATION information, uint size, IntPtr returned);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool TerminateJobObject(IntPtr job, uint exitCode);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool InitializeProcThreadAttributeList(IntPtr list, int count, uint flags, ref IntPtr size);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool UpdateProcThreadAttribute(IntPtr list, uint flags, UIntPtr attribute, IntPtr value, IntPtr size, IntPtr previous, IntPtr returned);
    [DllImport("kernel32.dll")] private static extern void DeleteProcThreadAttributeList(IntPtr list);
    [DllImport("kernel32.dll", SetLastError = true, CharSet = CharSet.Unicode)] private static extern bool CreateProcess(string application, StringBuilder commandLine, IntPtr processSecurity, IntPtr threadSecurity, bool inheritHandles, uint flags, IntPtr environment, string directory, ref STARTUPINFOEX startup, out PROCESS_INFORMATION process);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern uint ResumeThread(IntPtr thread);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern IntPtr OpenProcess(uint access, bool inherit, int pid);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool GetProcessTimes(IntPtr process, out long creation, out long exit, out long kernel, out long user);
    [DllImport("kernel32.dll", SetLastError = true, CharSet = CharSet.Unicode)] private static extern bool QueryFullProcessImageName(IntPtr process, uint flags, StringBuilder name, ref uint size);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool GetExitCodeProcess(IntPtr process, out uint code);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool TerminateProcess(IntPtr process, uint code);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern uint WaitForSingleObject(IntPtr handle, uint milliseconds);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern uint WaitForMultipleObjects(uint count, IntPtr[] handles, bool all, uint milliseconds);
    [DllImport("kernel32.dll")] private static extern IntPtr GetCurrentProcess();
    [DllImport("kernel32.dll")] private static extern uint GetCurrentProcessId();
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool DuplicateHandle(IntPtr sourceProcess, IntPtr source, IntPtr targetProcess, out IntPtr target, uint access, bool inherit, uint options);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern IntPtr GetStdHandle(int id);
    [DllImport("kernel32.dll", SetLastError = true, CharSet = CharSet.Unicode)] private static extern IntPtr CreateFile(string path, uint access, uint share, ref SECURITY_ATTRIBUTES security, uint disposition, uint flags, IntPtr template);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool CloseHandle(IntPtr handle);
}
