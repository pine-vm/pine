using AwesomeAssertions;
using Pine.CLI;
using Xunit;

namespace Pine.IntegrationTests.CLI;

public class SshKnownHostsTests
{
    private const string Key = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHi8QOu1efUXY5JCK51sVDGCmernHCk+ZXaXEH0xmbc9";

    private const string Fingerprint = "SHA256:hpn+EdATA5FMiLrpTyh91wZtWUtmxq+ju9drPlwVKAU";

    [Theory]
    [InlineData("worker.example")]
    [InlineData("|1|NUiJdygqXcHbNjfy1VacVVWMaFI=|Tndtbc1BH7Y0PWHIEXxyO0QDAzk=")]
    public void Ssh_known_hosts_trusts_only_matching_keys(string hostField)
    {
        var known = SshKnownHosts.ParseMatches($"# Host found: line 1\n{hostField} {Key} fixture comment\n");

        known.HasEntries.Should().BeTrue();
        known.Trusts(Fingerprint).Should().BeTrue();
        known.Trusts("SHA256:ohD8VZEXGWo6Ez8GSEJQ9WpafgLFsOfLOtGGQCQo6Og").Should().BeFalse();
    }

    [Fact]
    public void Ssh_known_hosts_rejects_a_revoked_key_even_if_it_is_also_listed_as_trusted()
    {
        var known = SshKnownHosts.ParseMatches($"worker.example {Key}\n@revoked worker.example {Key}\n");

        known.HasEntries.Should().BeTrue();
        known.Trusts(Fingerprint).Should().BeFalse();
    }

    [Fact]
    public void Ssh_known_hosts_does_not_treat_a_certificate_authority_as_an_unknown_host()
    {
        var known = SshKnownHosts.ParseMatches($"@cert-authority worker.example {Key}\n");

        known.HasEntries.Should().BeTrue();
        known.Trusts(Fingerprint).Should().BeFalse();
    }
}
