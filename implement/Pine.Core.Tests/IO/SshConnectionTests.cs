using AwesomeAssertions;
using Pine.Core.IO;
using System;
using Xunit;

namespace Pine.Core.Tests.IO;

public class SshConnectionTests
{
    [Theory]
    [InlineData("SHA256:ohD8VZEXGWo6Ez8GSEJQ9WpafgLFsOfLOtGGQCQo6Og")]
    [InlineData("ohD8VZEXGWo6Ez8GSEJQ9WpafgLFsOfLOtGGQCQo6Og")]
    public void Accepts_openssh_sha256_fingerprints(string fingerprint) =>
        SshConnection.ParseFingerprint(fingerprint).Should().Be("ohD8VZEXGWo6Ez8GSEJQ9WpafgLFsOfLOtGGQCQo6Og");

    [Theory]
    [InlineData("MD5:97:70:33:82:fd:29:3a:73:39:af:6a:07:ad:f8:80:49")]
    [InlineData("SHA256:ohD8VZEXGWo6Ez8GSEJQ9WpafgLFsOfLOtGGQCQo6O!")]
    [InlineData("SHA256:ohD8VZEXGWo6Ez8GSEJQ9WpafgLFsOfLOtGGQCQo6Oh")]
    public void Rejects_unsupported_or_malformed_fingerprints(string fingerprint)
    {
        Action parse = () => SshConnection.ParseFingerprint(fingerprint);
        parse.Should().Throw<ArgumentException>();
    }
}
