# Typify

**Typify declares line-oriented languages, checks their programs and builds their meanings as data.**

[typify.science](https://typify.science) · [Installation Guide](docs/install.md) · [Language Wiki](https://github.com/CMZN-Consulting/typify/wiki/Language) · [Metalogic (Lean 4)](https://github.com/CMZN-Consulting/typify/wiki/Metalogic) · [Examples](https://github.com/CMZN-Consulting/typify/wiki/Examples) · [MCP Server](mcp/README.md) · [Packages](https://github.com/orgs/CMZN-Consulting/packages?repo_name=typify) · [Releases](https://github.com/CMZN-Consulting/typify/releases)

---

- **Self-describing `#lang typify`** — Declare lexical classes (`is`), typed constructors (`term`), surface line forms (`form`, `does`), examples (`example`), multiplicity bounds (`count`), pure path state, and ordered rules in plain line-oriented files.
- **Deterministic checking & grammar emission** — Exact interval automata over pinned Unicode 17.0 categories, closed native diagnostic codes with source ranges, and GBNF grammar emission (`typify emit --gbnf`).
- **Machine-checked metalogic (`Lean 4`, zero `sorry`)** — Mechanically verified laws of [Formality](https://github.com/CMZN-Consulting/typify/wiki/Metalogic-Formality), [Conservative Extension](https://github.com/CMZN-Consulting/typify/wiki/Metalogic-Extension), and [Ontology Representation](https://github.com/CMZN-Consulting/typify/wiki/Metalogic-Ontology) in [`lean/`](lean).
- **Standalone native binaries & OCI packages** — Self-contained executables for Linux, macOS, and Windows with Sigstore build-provenance attestations, OCI packages on GitHub Packages (`ghcr.io`), and an optional stdio [MCP server](mcp/README.md).

## Install

The installer checks unpacked files against the archive's own manifest and prints the archive and manifest digests. For publisher provenance and the full set of file checks, follow the [installation guide](docs/install.md).

Install the standalone reader from [typify.science](https://typify.science) (downloads `latest` by default unless pinned via `TYPIFY_VERSION` (or, for `install.sh`, `--version`), verifies unpacked files against the archive's own `typify/MANIFEST.txt` and prints the archive and manifest SHA-256 without checking them against a published or attested digest, and omits the extra link, hard-link, directory-mode, empty-directory, and `MANIFEST.txt`-mode checks of [docs/install.md](docs/install.md), plus the entries-beside-`typify/` check in `install.ps1`; to verify authenticity, verify the attestation in [docs/install.md](docs/install.md)):

```sh
curl -fsSL https://typify.science/install.sh | sh
```

On Windows PowerShell:

```powershell
irm https://typify.science/install.ps1 | iex
```

### Shipped binaries & GitHub Packages

The `v1.0.0` release publishes standalone archives on [GitHub Releases](https://github.com/CMZN-Consulting/typify/releases/tag/v1.0.0) and OCI binary artifacts under [GitHub Packages](https://github.com/orgs/CMZN-Consulting/packages?repo_name=typify) (`ghcr.io/cmzn-consulting/typify:1.0.0` multi-platform index plus per-platform packages). No Racket installation is required. Source tag [`v1.0.1`](https://github.com/CMZN-Consulting/typify/tree/v1.0.1) has no GitHub Release binaries; to use `1.0.1`, run from source below.

| Platform         | Release archive                                                                                                               | GitHub Package (OCI)                                                                                                                    |
| ---------------- | ----------------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------- |
| Linux `x86_64`   | [typify-linux-x86_64.tar.gz](https://github.com/CMZN-Consulting/typify/releases/download/v1.0.0/typify-linux-x86_64.tar.gz)   | [`ghcr.io/cmzn-consulting/typify-linux-x86_64:1.0.0`](https://github.com/CMZN-Consulting/typify/pkgs/container/typify-linux-x86_64)     |
| Linux `ARM64`    | [typify-linux-aarch64.tar.gz](https://github.com/CMZN-Consulting/typify/releases/download/v1.0.0/typify-linux-aarch64.tar.gz) | [`ghcr.io/cmzn-consulting/typify-linux-aarch64:1.0.0`](https://github.com/CMZN-Consulting/typify/pkgs/container/typify-linux-aarch64)   |
| macOS `ARM64`    | [typify-macos-aarch64.tar.gz](https://github.com/CMZN-Consulting/typify/releases/download/v1.0.0/typify-macos-aarch64.tar.gz) | [`ghcr.io/cmzn-consulting/typify-macos-aarch64:1.0.0`](https://github.com/CMZN-Consulting/typify/pkgs/container/typify-macos-aarch64)   |
| Windows `x86_64` | [typify-windows-x86_64.zip](https://github.com/CMZN-Consulting/typify/releases/download/v1.0.0/typify-windows-x86_64.zip)     | [`ghcr.io/cmzn-consulting/typify-windows-x86_64:1.0.0`](https://github.com/CMZN-Consulting/typify/pkgs/container/typify-windows-x86_64) |

The [installation guide](docs/install.md) describes Sigstore build-provenance attestations (`gh attestation verify`, including login-free verification with a downloaded public bundle via `--bundle`) and manifest tree checks. To unpack an archive manually on Linux or macOS into a new, empty directory, starting from the directory that holds your one downloaded archive (so nothing sits beside `typify/` during the manifest tree check):

```sh
mkdir typify-install
tar -xzpf typify-*.tar.gz -C typify-install
cd typify-install
export PATH="$PWD/typify/bin:$PATH"
typify --version
```

On Windows, use PowerShell:

```powershell
New-Item -ItemType Directory typify-install | Out-Null
Expand-Archive typify-windows-x86_64.zip -DestinationPath typify-install
Set-Location typify-install
$env:Path = "$PWD\typify\bin;$env:Path"
typify --version
```

## Check a catalog

Save the declaration as `catalog-language.typify`.

```typify
#lang typify
declare : Catalog
file : catalog.typify
is : category = "book" | "journal"
is : title = /[^=]+/
term : item : category title
form : item : <category> = <title>
does : item <category> <title>
example : item : book = Algebra
count : item = 1..*
end!
```

Save the program as `catalog.typify`.

```typify
item : journal = Market Research
```

```sh
typify check catalog-language.typify Catalog catalog.typify --json
```

The `terms` field is `[["item","journal","Market Research"]]`. The example declares which words belong to a category and how an accepted line becomes an `item` term. A consumer gives that term its application-specific behavior.

## Ask what a word means

A program can contain `? : item`. To see the definition of `item` in this catalog, run the reader's `ask` command:

```sh
typify ask catalog-language.typify Catalog item
```

The answer includes the form you can write, the term it produces, its count and its example. The optional [MCP server](mcp/README.md) exposes word lookup, program checks and plan previews to editors and models.

## Metalogic (`Lean 4`)

[`lean/`](lean) mechanizes a facts-only declaration fragment of Typify v1 under `leanprover/lean4:v4.36.0` with zero comments, zero user axioms, and zero `sorry` placeholders:

| Law                         | Wiki page                                                                                 | Statement & Proof                                                                                                                             |
| --------------------------- | ----------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------- |
| **Formality**               | [Metalogic-Formality](https://github.com/CMZN-Consulting/typify/wiki/Metalogic-Formality) | [`FormalityStatement.lean`](lean/TypifyMetalogic/FormalityStatement.lean) · [`FormalityProof.lean`](lean/TypifyMetalogic/FormalityProof.lean) |
| **Conservative Extension**  | [Metalogic-Extension](https://github.com/CMZN-Consulting/typify/wiki/Metalogic-Extension) | [`ExtensionStatement.lean`](lean/TypifyMetalogic/ExtensionStatement.lean) · [`ExtensionProof.lean`](lean/TypifyMetalogic/ExtensionProof.lean) |
| **Ontology Representation** | [Metalogic-Ontology](https://github.com/CMZN-Consulting/typify/wiki/Metalogic-Ontology)   | [`OntologyStatement.lean`](lean/TypifyMetalogic/OntologyStatement.lean) · [`OntologyProof.lean`](lean/TypifyMetalogic/OntologyProof.lean)     |

The release-blocking check `Lean / zero sorry` (`scripts/metalogic-check.py`) compiles every tracked `.lean` module, audits kernel axiom dependencies, reflects each `Prop` mechanically into canonical TeX, and replays [`test/metalogic-conformance.json`](test/metalogic-conformance.json) against the packaged reader.

Tagged releases require all six wiki proof and statement links to point to the exact release commit. A manual branch rehearsal also accepts links to the wiki’s published release when that tag is an ancestor and its Lean tree, reader source and conformance fixture match the candidate byte for byte. The verification receipt records both commits.

## Documentation

- **Guides & Reference**: [Documentation Wiki](https://github.com/CMZN-Consulting/typify/wiki) · [Language](https://github.com/CMZN-Consulting/typify/wiki/Language) · [Command line](https://github.com/CMZN-Consulting/typify/wiki/Command-line) · [Examples](https://github.com/CMZN-Consulting/typify/wiki/Examples)
- **Repository Specs**: [Installing & Verifying Typify](docs/install.md) · [Diagnostic Formats](docs/diagnostics.md) · [Ordered Plan Wire Format](docs/plan-wire.md) · [Observed Inputs](docs/inputs.md) · [Stage 5 Consumer Gate](docs/stage5.md)
- **Conformance & Tooling**: [Public Conformance Corpus](test/corpus/MANIFEST.md) (the frozen corpus manifest cites `typify-v1-definition-2026-11-07.md`, whose text is not published in this repository; `racket test/blind-corpus.rkt` compares the reader with the 101 frozen v12 cases plus the independently frozen Stage 4 additions in [test/overlays/README.md](test/overlays/README.md), which add 23 expected output members across 11 invocations in 10 cases; all 101 cases pass with them, and against the original v12 wire (`--legacy-v12`) 91 of the 101 pass and the other 10 differ only by those added members) · [MCP Authoring Server](mcp/README.md) · [MIT License & Third-Party Notices](LICENSE)

## Work from source

With Racket 9.3 CS in a checkout, run the reader directly:

```sh
raco pkg install --scope user --no-setup --deps fail --name typify --link ./src
raco make src/main.rkt
racket src/main.rkt --version
racket src/main.rkt emit Typify
```

With Bun installed, run `bun install --frozen-lockfile` and `bun run format:check` to check repository layout. `bun run format` applies the changes. The shared formatter is a development dependency. Reader builds and installations require no Bun packages. The shared CLI formats tracked documentation, scripts, configuration and Racket source. For `.rkt` files, both commands select `scripts/format.rkt`, the same printer the kernel uses. For `.typify` files they run the reader from this checkout, so contributors can work on the language without installing a previous release. Files listed in `.formatterignore` keep their bytes for independent replay.

To format declarations and programs from the example above with the reader in your checkout, run:

```sh
racket src/main.rkt fmt catalog-language.typify --write
racket src/main.rkt fmt catalog-language.typify Catalog catalog.typify --write
```

- **Runtime & grammar**: The runtime depends only on the Racket `base` package. Class matching uses interval automata and pinned Unicode 17.0 data without an external solver. Source `.rkt` and `.lean` files contain no comments; declarations carry formal syntax and terms, while prose belongs in documentation. Emitted grammars recognize line formation under declared forms and classes, while the reader separately enforces counts, ordering, library evaluations, and declaration references. Inspect host-derived state bounds via `racket src/main.rkt check catalog-language.typify --bounds --json`.
- **Diagnostics**: Native diagnostics use the closed registry in [src/diagnostics.rkt](src/diagnostics.rkt) and report in deterministic file, line, column, and detection order. Empty class languages emit non-fatal `N_CLASS_EMPTY` notes with explicit `empty` witness records; file, usage, and missing-file diagnostics carry a null range; `diagnostic-data-projection` selects each code's required comparison fields.
- **Verification**: Run `racket test/smoke.rkt` for a fast Racket-only check. For the full test suite (`raco test test`), build the pinned independent GBNF validator (`CMake` and a C++ compiler) using the preparation steps in [`.github/workflows/ci.yml`](.github/workflows/ci.yml). `racket scripts/ci.rkt --defer-blind --output kernel-check.json` measures internal kernel checks separately from full frozen-corpus replay (`TYPIFY_BLIND_MODE=full`) and `Lean / zero sorry` verification.
