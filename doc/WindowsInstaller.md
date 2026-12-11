# Build Windows installer using GitHub Actions

The workflow `.github/workflows/release-windows.yml` cross-builds the
Windows installer in the `swipl-mingw-build` container and has the
result Authenticode-signed by [SignPath](https://signpath.io), which we
use under their free plan for open source projects.

## Automated

Push a release tag `VX.Y.Z` or `VX.Y.Z-REL`. The installer is named
`swipl-X.Y.Z-REL.<arch>.exe`, where REL defaults to 1, so `V11.0.2-2`
produces `swipl-11.0.2-2.x64.exe`. X.Y.Z must match `VERSION` in the
tagged sources. The release number reaches the build as the CMake
variable `SWIPL_PACKAGE_RELEASE`, passed through the container's `OPTS`.

## By hand

    gh workflow run release-windows.yml -f ref=master
    gh run watch
    gh run download -n swipl-<version>-1.x64.exe

Downloads ``swipl-<version>-1.x64.exe{,sha256}``. The run also leaves
artifacts `unsigned-installer-x64` and `unsigned-installer-arm64`, which
is what was submitted for signing; a bare `gh run download` fetches all
of them.

## Signing

Signing is part of the run: the installer is uploaded as the
`unsigned-installer-<arch>` artifact, a signing request is submitted,
and the job blocks until SignPath returns the signed file. Runs
triggered by a `V*` tag use the `release-signing` policy and get the
SignPath Foundation release certificate; all other runs use
`test-signing`, whose certificate is not trusted by Windows. Should the
policy require an approver, do so at <https://app.signpath.io>; the job
waits up to five hours. The organisation, project and policy are spelled out
in the workflow.

Verify the download on Linux with `osslsigncode verify -CAfile r45.pem
...`, where `r45.pem` is the GlobalSign code-signing root (see
`CODE_SIGNING.md`; without it the check fails), and on Windows with
`Get-AuthenticodeSignature` or the *Digital Signatures* tab of the file
properties.

### One-time setup

  - Add the predefined *GitHub.com* trusted build system to the SignPath
    organisation and link it to the project.
  - Install the SignPath GitHub App on the repository and grant it
    access. SignPath uses it to verify the artifact's origin.
  - Store an API token of a user with submitter rights on both signing
    policies as the repository secret `SIGNPATH_API_TOKEN`.
  - Restrict the `release-signing` policy to release tags
    (`refs/tags/V*`) and require approval of each request.

### Testing changes to the workflow

A dispatched run always uses the `test-signing` policy, so it only
signs from a branch that policy accepts. Dispatch the workflow
definition from that branch, choosing separately which sources it
builds:

    gh workflow run release-windows.yml --ref <branch> -f ref=master

Nothing is published to a GitHub release unless the run was triggered by
a `V*` tag.
