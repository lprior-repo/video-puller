using System;
using System.ComponentModel;
using System.IO;
using System.Runtime.InteropServices;
using System.Text;
using System.Text.RegularExpressions;

// Native executable entrypoint for Gleam fixtures. This adapter only preserves
// argv, standard handles, exit status and Windows process containment.
internal static class GleamFixtureHost
{
    internal static int Run(string[] arguments)
    {
        string executable = Environment.GetEnvironmentVariable("VP_ACCEPTANCE_ERL");
        string module = Environment.GetEnvironmentVariable("VP_ACCEPTANCE_FIXTURE_MODULE");
        string paths = Environment.GetEnvironmentVariable("VP_ACCEPTANCE_BEAM_PATHS");
        if (String.IsNullOrEmpty(executable) || String.IsNullOrEmpty(paths) ||
            !Regex.IsMatch(module ?? "", "^[a-z][a-z0-9_@]*$"))
            throw new InvalidOperationException("Gleam fixture runtime, code paths and module are required");
        StringBuilder command = new StringBuilder(NativeProbe.Quote(executable));
        foreach (string argument in new[] { "+S", "1:1", "+SDcpu", "1", "+SDio", "1", "-noshell", "-pa" })
            command.Append(' ').Append(NativeProbe.Quote(argument));
        foreach (string path in paths.Split(Path.PathSeparator))
        {
            if (!Directory.Exists(path)) throw new DirectoryNotFoundException("Fixture code directory is missing: " + path);
            command.Append(' ').Append(NativeProbe.Quote(path));
        }
        command.Append(" -eval ").Append(NativeProbe.Quote("io:setopts(standard_io,[{encoding,unicode}]), io:setopts(standard_error,[{encoding,unicode}]), try '" + module + "':main(), halt(0) catch C:R:S -> io:format(standard_error,\"~p:~p~n~p~n\",[C,R,S]), halt(1) end."));
        command.Append(" -extra ").Append(NativeProbe.Quote(Path.GetFileNameWithoutExtension(System.Diagnostics.Process.GetCurrentProcess().MainModule.FileName)));
        foreach (string argument in arguments) command.Append(' ').Append(NativeProbe.Quote(argument));
        IntPtr job = CreateJobObject(IntPtr.Zero, null);
        if (job == IntPtr.Zero) throw new Win32Exception();
        ProcessInformation process = new ProcessInformation();
        try
        {
            JobLimits limits = new JobLimits(); limits.Basic.LimitFlags = 0x2000; // KILL_ON_JOB_CLOSE
            if (!SetInformationJobObject(job, 9, ref limits, (uint)Marshal.SizeOf(typeof(JobLimits)))) throw new Win32Exception();
            StartupInfo startup = new StartupInfo(); startup.Size = Marshal.SizeOf(typeof(StartupInfo)); startup.Flags = 0x100;
            startup.Input = GetStdHandle(-10); startup.Output = GetStdHandle(-11); startup.Error = GetStdHandle(-12);
            // Assign the suspended child before it can spawn the BEAM process.
            if (!CreateProcess(executable, command, IntPtr.Zero, IntPtr.Zero, true, 0x08000004,
                IntPtr.Zero, null, ref startup, out process)) throw new Win32Exception();
            if (!AssignProcessToJobObject(job, process.Process)) throw new Win32Exception();
            if (ResumeThread(process.Thread) == UInt32.MaxValue) throw new Win32Exception();
            CloseHandle(startup.Input);
            if (startup.Output != startup.Input) CloseHandle(startup.Output);
            if (startup.Error != startup.Input && startup.Error != startup.Output) CloseHandle(startup.Error);
            if (WaitForSingleObject(process.Process, UInt32.MaxValue) != 0) throw new Win32Exception();
            uint code; if (!GetExitCodeProcess(process.Process, out code)) throw new Win32Exception();
            return unchecked((int)code);
        }
        finally
        {
            if (process.Process != IntPtr.Zero) { TerminateProcess(process.Process, 1); CloseHandle(process.Process); }
            if (process.Thread != IntPtr.Zero) CloseHandle(process.Thread);
            CloseHandle(job);
        }
    }

    [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)] private struct StartupInfo
    {
        internal int Size; internal string Reserved, Desktop, Title;
        internal uint X, Y, Width, Height, XChars, YChars, Fill, Flags;
        internal ushort Show, ReservedSize; internal IntPtr ReservedBytes, Input, Output, Error;
    }
    [StructLayout(LayoutKind.Sequential)] private struct ProcessInformation
    { internal IntPtr Process, Thread; internal uint ProcessId, ThreadId; }
    [StructLayout(LayoutKind.Sequential)] private struct BasicLimits
    {
        internal long ProcessTime, JobTime; internal uint LimitFlags;
        internal UIntPtr MinWorkingSet, MaxWorkingSet; internal uint ActiveProcesses;
        internal UIntPtr Affinity; internal uint Priority, Scheduling;
    }
    [StructLayout(LayoutKind.Sequential)] private struct IoCounters
    { internal ulong ReadOperations, WriteOperations, OtherOperations, ReadBytes, WriteBytes, OtherBytes; }
    [StructLayout(LayoutKind.Sequential)] private struct JobLimits
    { internal BasicLimits Basic; internal IoCounters Io; internal UIntPtr ProcessMemory, JobMemory, PeakProcessMemory, PeakJobMemory; }
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)] private static extern IntPtr CreateJobObject(IntPtr attributes, string name);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool SetInformationJobObject(IntPtr job, int kind, ref JobLimits limits, uint size);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)] private static extern bool CreateProcess(string application, StringBuilder command, IntPtr processAttributes, IntPtr threadAttributes, bool inherit, uint flags, IntPtr environment, string directory, ref StartupInfo startup, out ProcessInformation process);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool AssignProcessToJobObject(IntPtr job, IntPtr process);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern uint ResumeThread(IntPtr thread);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern uint WaitForSingleObject(IntPtr handle, uint timeout);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool GetExitCodeProcess(IntPtr process, out uint code);
    [DllImport("kernel32.dll", SetLastError = true)] private static extern bool TerminateProcess(IntPtr process, uint code);
    [DllImport("kernel32.dll")] private static extern IntPtr GetStdHandle(int kind);
    [DllImport("kernel32.dll")] private static extern bool CloseHandle(IntPtr handle);
}
