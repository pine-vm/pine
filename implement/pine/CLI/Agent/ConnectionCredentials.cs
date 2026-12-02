using System;
using System.IO;
using System.Runtime.InteropServices;
using System.Text;

namespace Pine.CLI.Agent;

internal static class ConnectionCredentials
{
    public static string? Read(string? environment, Guid? id)
    {
        if (environment is not null)
        {
            return
                Environment.GetEnvironmentVariable(environment) is { Length: > 0 } value
                ?
                value
                :
                throw new ArgumentException($"Credential environment variable {environment} is not set.");
        }

        if (id is null)
            return null;

        RequireVault();

        if (!CredRead(Target(id.Value), 1, 0, out var address))
            throw new IOException("Could not read the saved Windows credential.");

        try
        {
            var credential = Marshal.PtrToStructure<NativeCredential>(address);
            return Marshal.PtrToStringUni(credential.Blob, checked((int)credential.BlobSize / 2));
        }
        finally
        {
            CredFree(address);
        }
    }

    public static Guid Save(string secret)
    {
        RequireVault();
        var id = Guid.NewGuid();
        var size = Encoding.Unicode.GetByteCount(secret);

        if (size > 2560)
            throw new ArgumentException("Credential exceeds the Windows Credential Manager size limit.");

        var blob = Marshal.StringToCoTaskMemUni(secret);

        try
        {
            var credential =
                new NativeCredential { Type = 1, Target = Target(id), BlobSize = (uint)size, Blob = blob, Persist = 2 };

            if (!CredWrite(ref credential, 0))
                throw new IOException("Could not save the secret in Windows Credential Manager.");

            return id;
        }
        finally
        {
            Marshal.ZeroFreeCoTaskMemUnicode(blob);
        }
    }

    public static void Remove(Guid id)
    {
        RequireVault();

        if (!CredDelete(Target(id), 1, 0) && Marshal.GetLastPInvokeError() != 1168)
            throw new IOException("Could not remove the previous Windows credential.");
    }

    private static void RequireVault()
    {
        if (!OperatingSystem.IsWindows())
        {
            throw new ArgumentException(
                "This controller does not have a supported credential vault. Use an environment variable reference.");
        }
    }

    private static string Target(Guid id) => "Pine.Sessions.Connection/" + id.ToString("N");

    [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)]
    private struct NativeCredential
    {
        public uint Flags, Type;

        public string Target, Comment;

        public long LastWritten;

        public uint BlobSize;

        public IntPtr Blob;

        public uint Persist, AttributeCount;

        public IntPtr Attributes;

        public string Alias, Username;
    }

    [DllImport("advapi32.dll", EntryPoint = "CredReadW", CharSet = CharSet.Unicode, SetLastError = true)]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static extern bool CredRead(string target, uint type, uint flags, out IntPtr credential);

    [DllImport("advapi32.dll", EntryPoint = "CredWriteW", CharSet = CharSet.Unicode, SetLastError = true)]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static extern bool CredWrite(ref NativeCredential credential, uint flags);

    [DllImport("advapi32.dll", EntryPoint = "CredDeleteW", CharSet = CharSet.Unicode, SetLastError = true)]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static extern bool CredDelete(string target, uint type, uint flags);

    [DllImport("advapi32.dll")]
    private static extern void CredFree(IntPtr credential);
}
