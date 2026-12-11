# 2. Build locally

The build turns the files in this repository into one R object, saved as
`export/data/curr/MYtraits.rds`. It takes a few minutes. You need git and an
internet connection for the first setup.

## 1. Get the repository

```sh
git clone https://github.com/hrlai/MYtraits.build.git
cd MYtraits.build
```

Run every command below from this folder, the project root.

## 2. Install uvr

[uvr](https://github.com/nbafrank/uvr) installs the pinned R version and the
exact package versions in `uvr.lock`. Do not use `install.packages()`, `pak`
or `renv` for this project.

```sh
# macOS and Linux
curl -fsSL https://raw.githubusercontent.com/nbafrank/uvr/main/install.sh | sh
```

```powershell
# Windows
irm https://raw.githubusercontent.com/nbafrank/uvr/main/install.ps1 | iex
```

The project is tested with the uvr version set as `UVR_VERSION` in
`.github/agent-setup.sh`. Check yours with `uvr --version`.

## 3. Install R and the packages

```sh
uvr r install "$(cat .r-version)"
uvr sync
```

The first command installs the R version pinned in `.r-version`. The second
installs every package in `uvr.lock` into `.uvr/library/`, inside the project.
It does not touch your other R libraries.

Some packages come from GitHub. If `uvr sync` fails with a GitHub error such
as HTTP 403, wait an hour, or set `GITHUB_PAT` to a GitHub personal access
token and run it again.

## 4. Build

From a terminal:

```sh
uvr run build.R
```

Or open the project in RStudio, Positron or VS Code, with the R version from
`.r-version`. `.Rprofile` links the project library and loads `traits.build`.
Then run:

```r
source("build.R")
```

When the build ends, `export/data/curr/MYtraits.rds` exists. The `export/`
folder is not tracked by git.

## Updating

To get the latest data, pull and build again:

```sh
git pull
uvr sync
uvr run build.R
```

`uvr sync` changes nothing when `uvr.lock` has not changed.

## Troubleshooting

- **Few traits, or a warning about `config/traits.yml`.** R is not running
  in a UTF-8 locale, and reads `config/traits.yml` only up to its first
  non-ASCII character. `.Rprofile` tries to fix this. If it warns that it
  could not, set `LANG=C.UTF-8` before you start R.
- **`.Rprofile` says the R version does not match `.r-version`.** Restart
  your IDE or terminal with the pinned R version.
- **`.Rprofile` says packages are not installed.** Run `uvr sync`.
- **`inst/taxonomy/` is missing.** That is expected. The build does not
  need the taxonomic reference. It is needed only to align new names: see
  [Taxonomy](../taxonomy/README.md).

Next: [Read and use](03-read-and-use.md).
