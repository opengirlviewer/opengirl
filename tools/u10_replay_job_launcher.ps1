# tools/u10_replay_job_launcher.ps1 - replay-only in-code deny + Job launcher.
# PURE ASCII. This controller is the only process agent_leg_launch.ps1 starts.
param(
    [Parameter(Mandatory=$true)][string]$Executable,
    [Parameter(Mandatory=$true)][string]$ArgumentJsonBase64,
    [string]$WorkingDirectory = "",
    [ValidateRange(1,86400)][int]$TimeoutSec = 3600,
    [ValidateSet("Terminate","Close")][string]$TimeoutMode = "Terminate",
    [string]$ChildStdoutPath = "",
    [string]$ChildStderrPath = ""
)

$ErrorActionPreference = "Stop"

$resolvedExecutable = (Resolve-Path -LiteralPath $Executable).Path
if (-not $WorkingDirectory) { $WorkingDirectory = Split-Path -Parent $resolvedExecutable }
$WorkingDirectory = (Resolve-Path -LiteralPath $WorkingDirectory).Path

try {
    $argumentJson = [Text.Encoding]::UTF8.GetString(
        [Convert]::FromBase64String($ArgumentJsonBase64))
    [string[]]$viewerArguments = [string[]](ConvertFrom-Json -InputObject $argumentJson)
} catch {
    throw "Replay launcher refuses malformed argument envelope"
}
if (-not ($viewerArguments | Where-Object { $_ -ceq "--replay-mode" -or $_ -ceq "--replay-test-mode" })) {
    throw "Replay launcher refuses argv without replay mode"
}
# Replay authority and target argv must describe the same mode. In particular,
# never accept --replay-test-mode and then silently remove it from the child.
[string[]]$launchArguments = [string[]]@($viewerArguments)

$native = @'
using System;
using System.Collections.Generic;
using System.ComponentModel;
using System.Runtime.InteropServices;
using System.Text;
using System.Threading;

public sealed class U10LaunchResult {
    public int RootProcessId;
    public int ExitCode;
    public bool TimedOut;
    public bool TerminateIssued;
    public bool JobKillOnClose;
    public bool JobEmpty;
    public bool JobClosedOnTimeout;
}

public static class U10ReplayJobLauncher {
    [StructLayout(LayoutKind.Sequential)]
    struct SECURITY_ATTRIBUTES {
        public Int32 nLength;
        public IntPtr lpSecurityDescriptor;
        public Int32 bInheritHandle;
    }

    [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)]
    struct STARTUPINFO {
        public Int32 cb;
        public string lpReserved;
        public string lpDesktop;
        public string lpTitle;
        public Int32 dwX;
        public Int32 dwY;
        public Int32 dwXSize;
        public Int32 dwYSize;
        public Int32 dwXCountChars;
        public Int32 dwYCountChars;
        public Int32 dwFillAttribute;
        public Int32 dwFlags;
        public Int16 wShowWindow;
        public Int16 cbReserved2;
        public IntPtr lpReserved2;
        public IntPtr hStdInput;
        public IntPtr hStdOutput;
        public IntPtr hStdError;
    }

    [StructLayout(LayoutKind.Sequential)]
    struct PROCESS_INFORMATION {
        public IntPtr hProcess;
        public IntPtr hThread;
        public UInt32 dwProcessId;
        public UInt32 dwThreadId;
    }

    [StructLayout(LayoutKind.Sequential)]
    struct JOBOBJECT_BASIC_LIMIT_INFORMATION {
        public Int64 PerProcessUserTimeLimit;
        public Int64 PerJobUserTimeLimit;
        public UInt32 LimitFlags;
        public UIntPtr MinimumWorkingSetSize;
        public UIntPtr MaximumWorkingSetSize;
        public UInt32 ActiveProcessLimit;
        public IntPtr Affinity;
        public UInt32 PriorityClass;
        public UInt32 SchedulingClass;
    }

    [StructLayout(LayoutKind.Sequential)]
    struct IO_COUNTERS {
        public UInt64 ReadOperationCount;
        public UInt64 WriteOperationCount;
        public UInt64 OtherOperationCount;
        public UInt64 ReadTransferCount;
        public UInt64 WriteTransferCount;
        public UInt64 OtherTransferCount;
    }

    [StructLayout(LayoutKind.Sequential)]
    struct JOBOBJECT_EXTENDED_LIMIT_INFORMATION {
        public JOBOBJECT_BASIC_LIMIT_INFORMATION BasicLimitInformation;
        public IO_COUNTERS IoInfo;
        public UIntPtr ProcessMemoryLimit;
        public UIntPtr JobMemoryLimit;
        public UIntPtr PeakProcessMemoryUsed;
        public UIntPtr PeakJobMemoryUsed;
    }

    [StructLayout(LayoutKind.Sequential)]
    struct JOBOBJECT_BASIC_ACCOUNTING_INFORMATION {
        public Int64 TotalUserTime;
        public Int64 TotalKernelTime;
        public Int64 ThisPeriodTotalUserTime;
        public Int64 ThisPeriodTotalKernelTime;
        public UInt32 TotalPageFaultCount;
        public UInt32 TotalProcesses;
        public UInt32 ActiveProcesses;
        public UInt32 TotalTerminatedProcesses;
    }

    [DllImport("kernel32.dll", EntryPoint = "CreateProcessW",
        CharSet = CharSet.Unicode, SetLastError = true)]
    static extern bool CreateProcess(string applicationName, StringBuilder commandLine,
        IntPtr processAttributes, IntPtr threadAttributes, bool inheritHandles,
        UInt32 creationFlags, IntPtr environment, string currentDirectory,
        ref STARTUPINFO startupInfo, out PROCESS_INFORMATION processInformation);

    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
    static extern IntPtr CreateJobObject(IntPtr attributes, string name);

    [DllImport("kernel32.dll", SetLastError = true)]
    static extern bool SetInformationJobObject(IntPtr job, int infoClass,
        ref JOBOBJECT_EXTENDED_LIMIT_INFORMATION info, UInt32 length);

    [DllImport("kernel32.dll", SetLastError = true)]
    static extern bool QueryInformationJobObject(IntPtr job, int infoClass,
        out JOBOBJECT_BASIC_ACCOUNTING_INFORMATION info, UInt32 length, IntPtr returnLength);

    [DllImport("kernel32.dll", SetLastError = true)]
    static extern bool AssignProcessToJobObject(IntPtr job, IntPtr process);

    [DllImport("kernel32.dll", SetLastError = true)]
    static extern bool TerminateJobObject(IntPtr job, UInt32 exitCode);

    [DllImport("kernel32.dll", SetLastError = true)]
    static extern bool TerminateProcess(IntPtr process, UInt32 exitCode);

    [DllImport("kernel32.dll", SetLastError = true)]
    static extern UInt32 ResumeThread(IntPtr thread);

    [DllImport("kernel32.dll", SetLastError = true)]
    static extern UInt32 WaitForSingleObject(IntPtr handle, UInt32 milliseconds);

    [DllImport("kernel32.dll", SetLastError = true)]
    static extern bool GetExitCodeProcess(IntPtr process, out UInt32 exitCode);

    [DllImport("kernel32.dll", SetLastError = true, CharSet = CharSet.Unicode)]
    static extern IntPtr CreateFile(string path, UInt32 access, UInt32 share,
        ref SECURITY_ATTRIBUTES security, UInt32 creation, UInt32 flags, IntPtr template);

    [DllImport("kernel32.dll")]
    static extern IntPtr GetStdHandle(Int32 which);

    [DllImport("kernel32.dll")]
    static extern bool CloseHandle(IntPtr handle);

    const UInt32 CREATE_UNICODE_ENVIRONMENT = 0x00000400;
    const UInt32 CREATE_SUSPENDED = 0x00000004;
    const UInt32 STARTF_USESTDHANDLES = 0x00000100;
    const UInt32 JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE = 0x00002000;
    const UInt32 WAIT_OBJECT_0 = 0x00000000;
    const UInt32 WAIT_TIMEOUT = 0x00000102;
    const UInt32 STILL_ACTIVE = 259;
    const UInt32 GENERIC_WRITE = 0x40000000;
    const UInt32 FILE_SHARE_READ = 0x00000001;
    const UInt32 FILE_SHARE_WRITE = 0x00000002;
    const UInt32 CREATE_ALWAYS = 2;
    const UInt32 FILE_ATTRIBUTE_NORMAL = 0x00000080;
    static readonly IntPtr INVALID_HANDLE_VALUE = new IntPtr(-1);
    static string QuoteArg(string value) {
        if (value.Length > 0 && value.IndexOfAny(new char[] {' ', '\t', '\n', '\v', '"'}) < 0)
            return value;
        StringBuilder quoted = new StringBuilder();
        quoted.Append('"');
        int slashes = 0;
        foreach (char c in value) {
            if (c == '\\') { slashes++; continue; }
            if (c == '"') {
                quoted.Append('\\', slashes * 2 + 1);
                quoted.Append('"');
                slashes = 0;
                continue;
            }
            quoted.Append('\\', slashes);
            slashes = 0;
            quoted.Append(c);
        }
        quoted.Append('\\', slashes * 2);
        quoted.Append('"');
        return quoted.ToString();
    }

    static StringBuilder BuildCommand(string executable, string[] arguments) {
        List<string> fields = new List<string>();
        fields.Add(QuoteArg(executable));
        foreach (string argument in arguments) fields.Add(QuoteArg(argument));
        return new StringBuilder(String.Join(" ", fields.ToArray()));
    }

    static UInt32 ActiveProcesses(IntPtr job) {
        JOBOBJECT_BASIC_ACCOUNTING_INFORMATION accounting;
        if (!QueryInformationJobObject(job, 1, out accounting,
                (UInt32)Marshal.SizeOf(typeof(JOBOBJECT_BASIC_ACCOUNTING_INFORMATION)), IntPtr.Zero))
            throw new Win32Exception(Marshal.GetLastWin32Error(), "job query failed");
        return accounting.ActiveProcesses;
    }

    static bool WaitForEmptyJob(IntPtr job, int milliseconds) {
        DateTime deadline = DateTime.UtcNow.AddMilliseconds(milliseconds);
        do {
            if (ActiveProcesses(job) == 0) return true;
            Thread.Sleep(20);
        } while (DateTime.UtcNow < deadline);
        return ActiveProcesses(job) == 0;
    }

    static IntPtr OpenOutput(string path) {
        if (String.IsNullOrEmpty(path)) return IntPtr.Zero;
        SECURITY_ATTRIBUTES security = new SECURITY_ATTRIBUTES();
        security.nLength = Marshal.SizeOf(security);
        security.bInheritHandle = 1;
        IntPtr handle = CreateFile(path, GENERIC_WRITE,
            FILE_SHARE_READ | FILE_SHARE_WRITE, ref security, CREATE_ALWAYS,
            FILE_ATTRIBUTE_NORMAL, IntPtr.Zero);
        if (handle == INVALID_HANDLE_VALUE)
            throw new Win32Exception(Marshal.GetLastWin32Error(), "output open failed");
        return handle;
    }

    public static U10LaunchResult Launch(string executable,
        string[] arguments, string currentDirectory, int timeoutMilliseconds,
        bool closeJobOnTimeout, string stdoutPath, string stderrPath) {
        U10LaunchResult result = new U10LaunchResult();
        result.JobKillOnClose = true;
        IntPtr job = IntPtr.Zero;
        IntPtr stdoutHandle = IntPtr.Zero;
        IntPtr stderrHandle = IntPtr.Zero;
        PROCESS_INFORMATION pi = new PROCESS_INFORMATION();
        bool processCreated = false;
        bool assigned = false;

        try {
            job = CreateJobObject(IntPtr.Zero, null);
            if (job == IntPtr.Zero)
                throw new Win32Exception(Marshal.GetLastWin32Error(), "job creation failed");
            JOBOBJECT_EXTENDED_LIMIT_INFORMATION limits = new JOBOBJECT_EXTENDED_LIMIT_INFORMATION();
            limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
            if (!SetInformationJobObject(job, 9, ref limits,
                    (UInt32)Marshal.SizeOf(typeof(JOBOBJECT_EXTENDED_LIMIT_INFORMATION))))
                throw new Win32Exception(Marshal.GetLastWin32Error(), "job limit failed");

            stdoutHandle = OpenOutput(stdoutPath);
            stderrHandle = OpenOutput(stderrPath);
            STARTUPINFO si = new STARTUPINFO();
            si.cb = Marshal.SizeOf(si);
            si.dwFlags = (Int32)STARTF_USESTDHANDLES;
            si.hStdInput = GetStdHandle(-10);
            si.hStdOutput = stdoutHandle != IntPtr.Zero ? stdoutHandle : GetStdHandle(-11);
            si.hStdError = stderrHandle != IntPtr.Zero ? stderrHandle : GetStdHandle(-12);
            StringBuilder command = BuildCommand(executable, arguments);
            if (!CreateProcess(executable, command, IntPtr.Zero, IntPtr.Zero, true,
                    CREATE_UNICODE_ENVIRONMENT | CREATE_SUSPENDED,
                    IntPtr.Zero, currentDirectory, ref si, out pi))
                throw new Win32Exception(Marshal.GetLastWin32Error(), "replay CreateProcess failed");
            processCreated = true;
            result.RootProcessId = unchecked((int)pi.dwProcessId);
            if (!AssignProcessToJobObject(job, pi.hProcess))
                throw new Win32Exception(Marshal.GetLastWin32Error(), "job assignment failed");
            assigned = true;
            if (ResumeThread(pi.hThread) == 0xFFFFFFFF)
                throw new Win32Exception(Marshal.GetLastWin32Error(), "root resume failed");
            DateTime deadline = DateTime.UtcNow.AddMilliseconds(timeoutMilliseconds);
            while (ActiveProcesses(job) != 0 && DateTime.UtcNow < deadline)
                Thread.Sleep(20);
            if (ActiveProcesses(job) != 0) {
                result.TimedOut = true;
                if (closeJobOnTimeout) {
                    if (!CloseHandle(job))
                        throw new Win32Exception(Marshal.GetLastWin32Error(), "timeout job close failed");
                    job = IntPtr.Zero;
                    result.JobClosedOnTimeout = true;
                    WaitForSingleObject(pi.hProcess, 5000);
                } else {
                    if (!TerminateJobObject(job, 124))
                        throw new Win32Exception(Marshal.GetLastWin32Error(), "timeout job termination failed");
                    result.TerminateIssued = true;
                    result.JobEmpty = WaitForEmptyJob(job, 5000);
                }
            } else {
                result.JobEmpty = true;
            }

            UInt32 code;
            if (!GetExitCodeProcess(pi.hProcess, out code))
                throw new Win32Exception(Marshal.GetLastWin32Error(), "GetExitCodeProcess failed");
            result.ExitCode = (code == STILL_ACTIVE && result.TimedOut) ? 124 : unchecked((int)code);
        } finally {
            if (pi.hThread != IntPtr.Zero) CloseHandle(pi.hThread);
            if (processCreated && !assigned) {
                TerminateProcess(pi.hProcess, 125);
            }
            if (job != IntPtr.Zero) {
                try {
                    if (assigned && ActiveProcesses(job) != 0) {
                        TerminateJobObject(job, 125);
                        WaitForEmptyJob(job, 5000);
                    }
                } finally { CloseHandle(job); }
            }
            if (pi.hProcess != IntPtr.Zero) CloseHandle(pi.hProcess);
            if (stdoutHandle != IntPtr.Zero) CloseHandle(stdoutHandle);
            if (stderrHandle != IntPtr.Zero) CloseHandle(stderrHandle);
        }
        return result;
    }
}
'@

Add-Type -TypeDefinition $native -Language CSharp

$launch = [U10ReplayJobLauncher]::Launch(
    $resolvedExecutable,
    $launchArguments,
    $WorkingDirectory,
    $TimeoutSec * 1000,
    ($TimeoutMode -eq "Close"),
    $ChildStdoutPath,
    $ChildStderrPath)

$row = [ordered]@{
    schema = "opengirl.u10.replay-job-launch.v2"
    isolation = "in-code-nonloopback-deny+job-kill-on-close"
    root_pid = $launch.RootProcessId
    exit_code = $launch.ExitCode
    timed_out = $launch.TimedOut
    terminate_issued = $launch.TerminateIssued
    job_kill_on_close = $launch.JobKillOnClose
    job_empty = $launch.JobEmpty
    job_closed_on_timeout = $launch.JobClosedOnTimeout
}
Write-Output ("[U10-C-LAUNCH] " + ($row | ConvertTo-Json -Compress))
if ($launch.TimedOut) { exit 124 }
exit $launch.ExitCode
