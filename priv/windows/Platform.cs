using System;
using System.ComponentModel;
using System.Diagnostics;
using System.IO;
using System.Runtime.InteropServices;
using System.Text;
using Microsoft.Win32.SafeHandles;

// Small OS boundary; arguments are never interpreted as PowerShell or cmd text.
internal static class Platform
{
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
    private static extern bool GetDiskFreeSpaceEx(string path, out ulong available, out ulong total, out ulong free);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
    private static extern bool GetVolumePathName(string path, StringBuilder root, uint length);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
    private static extern bool GetVolumeNameForVolumeMountPoint(string root, StringBuilder name, uint length);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
    private static extern SafeFileHandle CreateFile(string path, uint access, uint share, IntPtr security, uint disposition, uint flags, IntPtr template);
    [DllImport("kernel32.dll", SetLastError = true)]
    private static extern bool FlushFileBuffers(SafeFileHandle handle);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
    private static extern bool MoveFileEx(string source, string destination, uint flags);

    private static void Require(bool success)
    {
        if (!success) throw new Win32Exception(Marshal.GetLastWin32Error());
    }

    private static void SyncFile(string path, bool create)
    {
        // GENERIC_WRITE, shared read/write/delete, OPEN_ALWAYS or OPEN_EXISTING,
        // FILE_FLAG_WRITE_THROUGH. File buffers must flush before media deletion.
        using (SafeFileHandle handle = CreateFile(path, 0x40000000, 7, IntPtr.Zero,
            create ? 4u : 3u, 0x80000000, IntPtr.Zero))
        {
            Require(!handle.IsInvalid);
            Require(FlushFileBuffers(handle));
        }
    }

    public static int Main(string[] args)
    {
        try
        {
            if (args.Length < 2) throw new ArgumentException("Operation and path required");
            string path = Path.GetFullPath(args[1]);
            switch (args[0])
            {
                case "open-directory":
                    if (!Directory.Exists(path)) throw new DirectoryNotFoundException();
                    // Ask the user's shell to open the folder, then return. Explorer
                    // may reuse an existing window or keep running for its lifetime.
                    // This helper never waits for or terminates that GUI process.
                    using (Process opened = Process.Start(new ProcessStartInfo(path)
                    {
                        UseShellExecute = true,
                        Verb = "open",
                        ErrorDialog = false
                    })) { }
                    break;
                case "free-space":
                    if (!Directory.Exists(path)) throw new DirectoryNotFoundException();
                    ulong available, total, free;
                    Require(GetDiskFreeSpaceEx(path, out available, out total, out free));
                    Console.WriteLine(available / 1024);
                    break;
                case "volume-id":
                    if (!Directory.Exists(path)) throw new DirectoryNotFoundException();
                    StringBuilder root = new StringBuilder(32768);
                    StringBuilder name = new StringBuilder(128);
                    Require(GetVolumePathName(path, root, (uint)root.Capacity));
                    Require(GetVolumeNameForVolumeMountPoint(root.ToString(), name, (uint)name.Capacity));
                    Console.WriteLine(name.ToString());
                    break;
                case "prepare-ledger":
                    Directory.CreateDirectory(Path.GetDirectoryName(path));
                    SyncFile(path, true);
                    break;
                case "sync-file":
                    SyncFile(path, false);
                    break;
                case "publish-directory":
                    if (args.Length != 3) throw new ArgumentException("Destination required");
                    string destination = Path.GetFullPath(args[2]);
                    if (!Directory.Exists(path) || File.Exists(destination) || Directory.Exists(destination))
                        throw new IOException("Snapshot destination already exists or source missing");
                    // No replace flag; refuse overwriting another snapshot.
                    Require(MoveFileEx(path, destination, 8));
                    break;
                default: throw new ArgumentException("Unknown filesystem operation");
            }
            return 0;
        }
        catch (Exception error)
        {
            Console.Error.WriteLine(error.GetType().Name + ": " + error.Message);
            return 1;
        }
    }
}
