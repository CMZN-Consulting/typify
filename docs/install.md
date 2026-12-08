# Installing Typify

The commands below apply to the four packaged readers published on the [v1.0.0 release](https://github.com/CMZN-Consulting/typify/releases/tag/v1.0.0). For the `v1.0.1` source tag (which has no GitHub Release binaries), the source prerelease `v1.0.0-rc.1`, or the Racket stage tags `accepted/stage-1` through `accepted/stage-3` (not `v0.5.0`, which is the frozen TypeScript/Bun reader), follow the build commands of the [contributor instructions](#contributors-run-from-source) (the `--version` digest and `scripts/license-check.rkt` begin with `v1.0.0`). The macOS and Windows sections describe vendor-documented first-run behavior. The observed Linux checks are identified below.

## Archives

One archive per platform, with names that carry no version:

| Platform                      | Oldest system supported    | Archive                       |
| ----------------------------- | -------------------------- | ----------------------------- |
| Linux x86_64                  | Ubuntu 22.04 and its glibc | `typify-linux-x86_64.tar.gz`  |
| Linux aarch64 (ARM64)         | Ubuntu 22.04 and its glibc | `typify-linux-aarch64.tar.gz` |
| macOS aarch64 (Apple silicon) | macOS 15                   | `typify-macos-aarch64.tar.gz` |
| Windows x86_64                | Windows Server 2022        | `typify-windows-x86_64.zip`   |

No other platform has an archive. Each archive unpacks to a directory `typify/` holding the program, `typify/share/typify.typify` (the self-declaration, which you can check with `typify check typify/share/typify.typify --json`), `typify/LICENSE.md` (the license of Typify and the notices of the Racket runtime and of the native libraries inside the archive; source builds after commit `1fed1c8` pack `typify/LICENSE`) and `typify/MANIFEST.txt`. No Racket needs to be installed.

## Download

The newest release's archive is at `https://github.com/CMZN-Consulting/typify/releases/latest/download/ASSET`. A script or a project that must run the same program every time uses the versioned URL `https://github.com/CMZN-Consulting/typify/releases/download/vX.Y.Z/ASSET` (for example `v1.0.0`) and checks the hashes below.

```sh
curl -fLO https://github.com/CMZN-Consulting/typify/releases/download/v1.0.0/typify-linux-x86_64.tar.gz
```

On Windows, PowerShell has `curl.exe`:

```powershell
curl.exe -fLO https://github.com/CMZN-Consulting/typify/releases/download/v1.0.0/typify-windows-x86_64.zip
```

**GitHub Packages (OCI).** The same four attested archives and their `<platform>.MANIFEST.txt` files are also published as OCI artifacts on [GitHub Packages](https://github.com/orgs/CMZN-Consulting/packages?repo_name=typify) under `ghcr.io/cmzn-consulting/typify-<platform>:vX.Y.Z` (`linux-x86_64`, `linux-aarch64`, `macos-aarch64`, `windows-x86_64`) and indexed together under `ghcr.io/cmzn-consulting/typify:vX.Y.Z`. With an OCI client such as `oras`:

```sh
oras pull ghcr.io/cmzn-consulting/typify-linux-x86_64:v1.0.0
```

Verify the pulled archive and manifest with `gh attestation verify` and the unpacked tree check below in the exact same way as a release download.

## Unpack and run

Verify the archive first (next section). Unpack into a new, empty directory that does not hold the archive: the check below counts anything beside `typify/` as an extra entry. On Linux and macOS:

```sh
mkdir typify-install
tar -xpzf typify-linux-x86_64.tar.gz -C typify-install
cd typify-install
typify/bin/typify --version
```

On Windows, in PowerShell:

```powershell
New-Item -ItemType Directory typify-install | Out-Null
Expand-Archive typify-windows-x86_64.zip -DestinationPath typify-install
Set-Location typify-install
.\typify\bin\typify.exe --version
```

The program is `typify/bin/typify` (`typify/bin/typify.exe` on Windows). `--version` prints the version and the reader-source digest on one line, for example `1.0.0 sha256:` followed by 64 hexadecimal digits; `--version --json` gives the `version` and `build` fields. A checkout of the same commit prints the same digest (see [Contributors](#contributors-run-from-source)).

Keep the `typify/` directory whole: the program runs from the files under it, and a copy of `bin/typify` alone stops with `failed to start`. The whole directory can be moved. To run `typify` by name, put `typify/bin` on your `PATH`. The commands are described in the project's wiki page Command line.

## Verify a download

Each archive carries `typify/MANIFEST.txt`, one line per other file in the archive, sorted by path: `sha256`, mode (four octal digits, `0755` or `0644`) and path from the archive root, separated by two spaces. A release publishes, for each platform archive, the archive hash (the sha256 of the archive) and the manifest hash (the sha256 of its `MANIFEST.txt`). Both are subjects of the release's attestation and are listed in its notes.

**Attestation.** With the [GitHub CLI](https://cli.github.com/) (`gh`), signed in to GitHub (`gh auth login`, or a token in `GH_TOKEN`; without a sign-in and without `--bundle` the command stops before it checks anything):

```sh
gh attestation verify typify-linux-x86_64.tar.gz --repo CMZN-Consulting/typify \
  --signer-workflow CMZN-Consulting/typify/.github/workflows/release.yml --source-ref refs/tags/v1.0.0
gh attestation verify typify/MANIFEST.txt --repo CMZN-Consulting/typify \
  --signer-workflow CMZN-Consulting/typify/.github/workflows/release.yml --source-ref refs/tags/v1.0.0
```

Without a GitHub login, download the public SLSA build-provenance bundle linked on the repository's [attestations page](https://github.com/CMZN-Consulting/typify/attestations) (for `v1.0.0`, attestation `71852820` covers all four platform archives and their `MANIFEST.txt` files) and pass it with `--bundle` (run the command on `typify/MANIFEST.txt` from `typify-install` after unpacking):

```sh
curl -fsSL https://github.com/CMZN-Consulting/typify/attestations/71852820/download -o typify-v1.0.0.bundle.json
gh attestation verify typify-linux-x86_64.tar.gz --bundle typify-v1.0.0.bundle.json --repo CMZN-Consulting/typify \
  --signer-workflow CMZN-Consulting/typify/.github/workflows/release.yml --source-ref refs/tags/v1.0.0
gh attestation verify typify/MANIFEST.txt --bundle ../typify-v1.0.0.bundle.json --repo CMZN-Consulting/typify \
  --signer-workflow CMZN-Consulting/typify/.github/workflows/release.yml --source-ref refs/tags/v1.0.0
```

The commands require the file's SHA-256 in an attestation signed by the repository's release workflow for the specified tag. For another version, change the tag (and download that release's bundle from the attestations page). If you have independently pinned the release commit, add `--source-digest COMMIT`. Use `--format json` to inspect the verified statement and its named subjects. The command on the archive checks the archive; run the command on `typify/MANIFEST.txt` from the directory that holds `typify/`, after unpacking, to check the manifest.

The same downloaded bundle can also be verified without `gh` using [Cosign](https://docs.sigstore.dev/cosign/system_config/installation/) (v3):

```sh
cosign verify-blob-attestation --bundle typify-v1.0.0.bundle.json --new-bundle-format \
  --certificate-identity https://github.com/CMZN-Consulting/typify/.github/workflows/release.yml@refs/tags/v1.0.0 \
  --certificate-oidc-issuer https://token.actions.githubusercontent.com \
  --type https://slsa.dev/provenance/v1 typify-linux-x86_64.tar.gz
```

**By hand.** Compare the archive's sha256 with the hash from the attestation or from a pin you committed earlier: `sha256sum ARCHIVE` on Linux, `shasum -a 256 ARCHIVE` on macOS, `Get-FileHash -Algorithm SHA256 ARCHIVE` in PowerShell (it prints upper case; compare without regard to case). The release notes come from the same place as the archives, so a match with them shows only that the download is complete.

**The unpacked tree.** Run from the new, empty directory that now holds `typify/` and nothing else. On Linux and macOS, after `tar -xp` (without `-p`, a umask such as `077` clears mode bits and the mode check fails):

```sh
if command -v sha256sum >/dev/null; then
  sha256_of() { sha256sum "$1"; }
else
  sha256_of() { shasum -a 256 "$1"; }
fi
BAD=0
LISTED=0
[ -f typify/MANIFEST.txt ] || { echo "no typify/MANIFEST.txt here"; BAD=1; }
while read -r WANT MODE FILE; do
  LISTED=$((LISTED + 1))
  HAVE=$(sha256_of "$FILE" | cut -d ' ' -f 1)
  if [ "$HAVE" != "$WANT" ]; then
    echo "mismatch: $FILE"
    BAD=1
  elif [ -z "$(find "$FILE" -perm "$MODE")" ]; then
    echo "mode: $FILE"
    BAD=1
  fi
done < typify/MANIFEST.txt
[ "$LISTED" -gt 0 ] || BAD=1
FOUND=$(( $(find typify ! -type d ! -path typify/MANIFEST.txt | wc -l) ))
if [ "$FOUND" -ne "$LISTED" ]; then
  echo "files: $FOUND, listed: $LISTED"
  BAD=1
fi
[ "$(ls -A)" = typify ] || { echo "entries beside typify/"; BAD=1; }
[ -z "$(find typify ! -type f ! -type d)" ] || { echo "links or special files"; BAD=1; }
[ -z "$(find typify -type f -links +1)" ] || { echo "hard links"; BAD=1; }
[ -z "$(find typify -type d ! -perm 0755)" ] || { echo "directory modes"; BAD=1; }
[ -z "$(find typify -type d -empty)" ] || { echo "empty directories"; BAD=1; }
[ -n "$(find typify/MANIFEST.txt -perm 0644)" ] || { echo "mode: typify/MANIFEST.txt"; BAD=1; }
if [ "$BAD" -eq 0 ]; then echo ok; else echo FAILED; fi
[ "$BAD" -eq 0 ]
```

It prints each listed file that is missing or whose sha256 or mode differs, counts the files under `typify/` against the manifest's lines, and refuses entries beside `typify/`, links or special files, hard links, a directory whose mode is not `0755`, an empty directory, and a `MANIFEST.txt` whose mode is not `0644`; it ends with `ok` or `FAILED`. An extra file inside `typify/` is reported by the two counts, not by name. First check the manifest itself: verify its attestation, or compare `sha256sum typify/MANIFEST.txt` with the manifest hash from the attestation or your pin.

On Windows, in PowerShell, from the same new directory (the files carry no modes, so every line of the manifest reads `0644` and the sha256 column and the entry count are compared; it also refuses entries beside `typify/`, links, and empty directories, and it prints `ok` or `FAILED` without setting an exit status):

```powershell
(Get-FileHash -Algorithm SHA256 typify/MANIFEST.txt).Hash.ToLower()
$bad = 0
if (-not (Test-Path -LiteralPath typify/MANIFEST.txt -PathType Leaf)) { 'no typify/MANIFEST.txt here'; $bad = 1 }
$lines = @(Get-Content typify/MANIFEST.txt)
if ($lines.Count -eq 0) { $bad = 1 }
foreach ($line in $lines) {
  $want, $mode, $file = $line -split '  ', 3
  $have = (Get-FileHash -Algorithm SHA256 -LiteralPath $file -ErrorAction SilentlyContinue).Hash
  if ($have -ne $want) { "mismatch: $file"; $bad = 1 }
}
$manifest = (Get-Item -LiteralPath typify/MANIFEST.txt).FullName
$found = @(Get-ChildItem typify -Recurse -Force | Where-Object { (-not $_.PSIsContainer -or $_.LinkType) -and $_.FullName -ne $manifest }).Count
if ($found -ne $lines.Count) { "files: $found, listed: $($lines.Count)"; $bad = 1 }
$beside = @(Get-ChildItem -Force . | Where-Object { $_.Name -ne 'typify' })
if ($beside.Count -gt 0 -or -not (Test-Path -LiteralPath typify -PathType Container)) { 'entries beside typify/'; $bad = 1 }
$links = @(Get-ChildItem typify -Recurse -Force | Where-Object { $_.LinkType })
if ($links.Count -gt 0) { 'links in typify/'; $bad = 1 }
$empty = @(Get-ChildItem typify -Recurse -Force -Directory | Where-Object { @(Get-ChildItem -LiteralPath $_.FullName -Force).Count -eq 0 })
if ($empty.Count -gt 0) { 'empty directories'; $bad = 1 }
if ($bad -eq 0) { 'ok' } else { 'FAILED' }
```

Both checks were run on a stand-in archive that has the release layout, unpacked into a new empty directory each time (the shell check with GNU tools on Linux, the PowerShell check with PowerShell 7.7 on Linux). Each printed `ok` on the genuine tree and `FAILED` for an altered file, a removed file, an extra file, an entry beside `typify/`, the archive left beside `typify/`, an empty directory and a link; the shell check also refused a changed file mode, a directory mode of `0775`, a hard link and a `MANIFEST.txt` of mode `0666`. Neither check has been run on macOS or on Windows.

**Tags.** Release tags will be signed with the maintainer's key, which does not exist yet, so the tags of 1.0.x are unsigned; for a 1.0.x archive, the attestation is the check. Every tag the repository holds today is unsigned (`git verify-tag v1.0.0-rc.1` stops with `error: no signature found`). When a tag is signed, `git verify-tag vX.Y.Z` must exit with status 0 and `git rev-list -n 1 vX.Y.Z` must print the commit the attestation names; for an SSH signature `git verify-tag` exits with status 1 unless `gpg.ssh.allowedSignersFile` lists the maintainer's key, even when it prints `Good "git" signature`.

## What macOS and Windows may show

The programs in the 1.0 archives carry no publisher's code signature, and the macOS program is not notarized. Both systems may warn before the first run of such a program that came from a browser download. What they show for `typify` has not been observed. The release's automated docs run on macOS 15 and Windows Server 2022 checks that the program runs; it does not record what the systems show. Until a run records that, the paths below are what the vendors document, not what was seen.

- **macOS.** Apple's Platform Security guide says Gatekeeper "requests user approval before opening downloaded software for the first time". Apple Support's "Safely open apps on your Mac" describes opening an app that has not been notarized: try to open it, then open System Settings, Privacy & Security, scroll down and click Open Anyway. Removing the quarantine attribute from the unpacked directory is the other way: `xattr -dr com.apple.quarantine typify`.
- **Windows.** Microsoft's Smart App Control, on a Windows 11 machine where it is on, asks a cloud service about an app first and checks the signature only when the service cannot make a confident prediction; it blocks an app that is then found unsigned. Microsoft's `Unblock-File` page says the cmdlet "removes the Zone.Identifier alternate data stream", the mark that files downloaded from the internet carry: `Unblock-File typify-windows-x86_64.zip` before unpacking, or `Get-ChildItem -Recurse typify | Unblock-File` on an unpacked directory. Microsoft's pages do not say that removing the mark lifts a Smart App Control block: the Smart App Control page says there is currently no way to bypass it for individual apps and offers turning it off or a signed app. SmartScreen may also warn; its wording for `typify` is not recorded.

Whether a download made with `curl` or `curl.exe`, or the unpacking of an archive, leaves such a mark depends on the tool and the system; this guide does not promise either way.

## Contributors: run from source

Contributors and anyone running from source (including source tag `v1.0.1`) need Racket 9.3 CS. A user of the `v1.0.0` release archives does not.

```sh
raco pkg install --scope user --no-setup --deps fail --name typify --link ./src
raco make src/main.rkt
racket src/main.rkt --version
racket src/main.rkt emit Typify
```

After editing or pulling reader sources, run `raco make src/main.rkt` again. The digest is embedded at compilation. An existing Racket cache can still report the previous digest until it is rebuilt. After rebuilding, `racket src/main.rkt --version` reports the same digest as a standalone build from those sources.

The [README](../README.md) describes the tests and grammar validator. Run `racket scripts/license-check.rkt` to check file coverage, third-party notices and locked dependencies against `scripts/license-inventory.json`. The optional [MCP server](../mcp/README.md) has its own setup guide.

## Pin Typify in a project

A project that runs Typify in its build, its CI or its own install commits a pin and installs only what matches it: the release's tag, the Typify commit the attestation names, and for each platform it supports the archive hash and the manifest hash. Its install takes the archive for its platform and stops on one the pin does not list, downloads it by the versioned URL, checks the archive's sha256 against the pin, unpacks it into a cache keyed by that hash, checks the manifest hash and every file against the manifest, and checks both again on every use. It never builds Typify and never chooses between downloading and building by what the machine has installed. A pin moves to a new release with hashes taken from that release's attestation, never from the release notes or a file beside the release.
