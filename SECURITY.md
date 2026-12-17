# Security policy

## Reporting a vulnerability

**Please do not open a public issue or pull request for a security
problem.** Issues and pull requests are visible to everyone, and a working
description of a data-disclosure weakness must not be public before there is
a fix or a mitigation.

Report it privately instead, through GitHub's **private vulnerability
reporting**:

1. Open the **Security** tab of the repository.
2. Choose **Report a vulnerability**.
3. Describe the problem, ideally with a reproducible example.

That opens a private security advisory, visible only to the maintainers and
anyone they invite, where a fix can be prepared before anything is made
public. If the button is not shown, the maintainer named in the package's
`DESCRIPTION` (`Authors@R`) will enable it on request.

## What is in scope

- Ordinary software vulnerabilities in the code or the CI workflows — for
  example exposure of a credential or token, or a way for the automation to
  run untrusted code outside its sandbox.
- For the DataSHIELD packages, **disclosure-control weaknesses**: any way an
  analyst could reconstruct, or narrow down to, an **individual-level
  record** by combining released DataSHIELD functions (across packages, with
  native R in between), beyond what the disclosure settings are meant to
  allow — including bypasses of the `nfilter.*` thresholds or the
  `datashield.privacyControlLevel` blocklists.

Please demonstrate a disclosure weakness against **synthetic or public test
data** (for example DSLite's test datasets, or a package's own mock data).
**Never send real study data, participant information, credentials, or
server details** — they are not needed to show that a method works, and they
must not be shared.

## Coordinated disclosure

We will acknowledge the report, agree on a fix or a mitigation (a
server-side check, a blocklist entry, a per-analyst call budget, or
guidance), and agree a date to publish the details once that is in place.
For weaknesses in the wider DataSHIELD platform — for example the `dsBase`
server package that these packages build on — we will help route the report
to the DataSHIELD core team.

## Our own testing

We red-team our packages for disclosure weaknesses using synthetic data
only. When the probe finds a reconstruction path, it is handled through this
same private process: the public record — a pull request, a release note —
carries only a short statement, and the reproducible method stays in the
private advisory until a fix or mitigation is out.
