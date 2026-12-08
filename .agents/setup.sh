#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT"

SUDO=""
if [ "$(id -u)" -ne 0 ]; then
  SUDO="sudo"
fi

# Strip non-interactive early-return guard from ~/.bashrc so PATH/env exports
# apply in non-interactive shells that source ~/.bashrc via BASH_ENV.
if [ -f "$HOME/.bashrc" ]; then
  sed -i '/case \$- in/,/esac/d' "$HOME/.bashrc" 2>/dev/null || true
fi
touch "$HOME/.bashrc"
grep -qxF 'export PATH="/usr/local/bin:$PATH"' "$HOME/.bashrc" \
  || echo 'export PATH="/usr/local/bin:$PATH"' >> "$HOME/.bashrc"
export PATH="/usr/local/bin:$PATH"

APT_PACKAGES=(
  ca-certificates
  curl
  gnupg
  dirmngr
  apt-transport-https
  jq
  r-base
  r-base-dev
  build-essential
  gfortran
  pkg-config
  cmake
  libcurl4-openssl-dev
  libssl-dev
  libxml2-dev
  libfontconfig1-dev
  libharfbuzz-dev
  libfribidi-dev
  libfreetype-dev
  libpng-dev
  libtiff-dev
  libjpeg-dev
  libcairo2-dev
  libudunits2-dev
  libhunspell-dev
  libgit2-dev
  libglpk-dev
  libgmp-dev
  libmpfr-dev
  pandoc
  qpdf
  ghostscript
  jags
)

missing_apt=0
for pkg in "${APT_PACKAGES[@]}"; do
  if ! dpkg-query -W -f='${Status}\n' "$pkg" 2>/dev/null | grep -qx 'install ok installed'; then
    missing_apt=1
    break
  fi
done

if [ "$missing_apt" -eq 1 ] || [ ! -f /etc/apt/sources.list.d/cran-r.list ]; then
  export DEBIAN_FRONTEND=noninteractive
  $SUDO apt-get update
  $SUDO apt-get install -y --no-install-recommends \
    ca-certificates curl gnupg dirmngr apt-transport-https jq

  if [ ! -f /etc/apt/sources.list.d/cran-r.list ]; then
    $SUDO install -d -m 0755 /etc/apt/keyrings
    curl -fsSL https://cloud.r-project.org/bin/linux/ubuntu/marutter_pubkey.asc \
      | $SUDO tee /etc/apt/keyrings/cran_ubuntu_key.asc >/dev/null
    CODENAME="$(. /etc/os-release && echo "$VERSION_CODENAME")"
    echo "deb [signed-by=/etc/apt/keyrings/cran_ubuntu_key.asc] https://cloud.r-project.org/bin/linux/ubuntu ${CODENAME}-cran40/" \
      | $SUDO tee /etc/apt/sources.list.d/cran-r.list >/dev/null
    $SUDO apt-get update
  fi

  $SUDO apt-get install -y --no-install-recommends "${APT_PACKAGES[@]}"
fi

TMP_QUARTO=""
TMPDIR_AIR=""
cleanup() {
  if [ -n "${TMP_QUARTO:-}" ]; then
    rm -f "$TMP_QUARTO"
  fi
  if [ -n "${TMPDIR_AIR:-}" ]; then
    rm -rf "$TMPDIR_AIR"
  fi
}
trap cleanup EXIT

if ! command -v quarto >/dev/null 2>&1; then
  export DEBIAN_FRONTEND=noninteractive
  ARCH="$(dpkg --print-architecture)"
  QUARTO_URL="$(curl -fsSL https://quarto.org/docs/download/_download.json \
    | jq -r --arg arch "$ARCH" '.assets[] | select(.name | endswith("linux-" + $arch + ".deb")) | .download_url' \
    | head -n 1)"
  if [ -z "$QUARTO_URL" ] || [ "$QUARTO_URL" = "null" ]; then
    echo "Failed to resolve Quarto download URL for architecture: $ARCH" >&2
    exit 1
  fi
  TMP_QUARTO="$(mktemp --suffix=.deb)"
  curl -fsSL "$QUARTO_URL" -o "$TMP_QUARTO"
  $SUDO apt-get install -y --no-install-recommends "$TMP_QUARTO"
  rm -f "$TMP_QUARTO"
  TMP_QUARTO=""
fi

if ! command -v air >/dev/null 2>&1; then
  case "$(uname -m)" in
    x86_64)  AIR_TARGET="x86_64-unknown-linux-gnu" ;;
    aarch64) AIR_TARGET="aarch64-unknown-linux-gnu" ;;
    *)       AIR_TARGET="" ;;
  esac
  if [ -n "$AIR_TARGET" ]; then
    TMPDIR_AIR="$(mktemp -d)"
    curl -fsSL "https://github.com/posit-dev/air/releases/latest/download/air-${AIR_TARGET}.tar.gz" \
      | tar -xz -C "$TMPDIR_AIR"
    AIR_BIN="$(find "$TMPDIR_AIR" -type f -name air | head -n 1)"
    if [ -z "$AIR_BIN" ]; then
      echo "Failed to find air binary in downloaded archive" >&2
      exit 1
    fi
    $SUDO install -m 0755 "$AIR_BIN" /usr/local/bin/air
    rm -rf "$TMPDIR_AIR"
    TMPDIR_AIR=""
  fi
fi

# Make the site library writable by the active user so non-interactive installs
# and `R --vanilla` (`R CMD check`) share one library without personal-lib prompts.
$SUDO mkdir -p /usr/local/lib/R/site-library
$SUDO chown -R "$(id -u):$(id -g)" /usr/local/lib/R/site-library

if ! grep -q '^# BEGIN serocalculator-p3m-config$' /etc/R/Rprofile.site 2>/dev/null; then
  $SUDO tee -a /etc/R/Rprofile.site >/dev/null <<'EOF'

# BEGIN serocalculator-p3m-config
local({
  os_lines <- tryCatch(readLines("/etc/os-release", warn = FALSE), error = function(e) character())
  m <- grep("^VERSION_CODENAME=", os_lines, value = TRUE)
  codename <- if (length(m)) sub('^VERSION_CODENAME=["\x27]?([^"\x27]+)["\x27]?$', "\\1", m[1L]) else ""
  if (nzchar(codename)) {
    options(
      repos = c(CRAN = sprintf("https://packagemanager.posit.co/cran/__linux__/%s/latest", codename)),
      HTTPUserAgent = sprintf(
        "R/%s R (%s)",
        getRversion(),
        paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"])
      ),
      Ncpus = max(1L, parallel::detectCores(logical = TRUE))
    )
  }
})
# END serocalculator-p3m-config
EOF
fi

Rscript -e 'if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")'

Rscript -e '
  dcf <- read.dcf("DESCRIPTION")
  fields <- intersect(
    c(
      "Depends",
      "Imports",
      "Suggests",
      "LinkingTo",
      "Config/Needs/roxygen2",
      "Config/Needs/lint",
      "Config/Needs/website",
      "Config/Needs/check"
    ),
    colnames(dcf)
  )
  raw_specs <- unlist(strsplit(paste(dcf[1, fields], collapse = ","), ","))
  raw_specs <- trimws(gsub("[[:space:]]+", " ", raw_specs))
  raw_specs <- raw_specs[nzchar(raw_specs)]

  extra_pkgs <- c(
    "devtools",
    "rcmdcheck",
    "usethis",
    "roxygen2",
    "spelling",
    "rmarkdown",
    "styler",
    "covr",
    "gh",
    "sessioninfo"
  )

  check_spec <- function(spec) {
    ver <- NA_character_
    if (grepl("\\(>=", spec)) {
      ver <- trimws(sub("^.*\\(>= *([^)]+)\\).*$", "\\1", spec))
    }
    pkg <- trimws(sub("\\(.*$", "", spec))
    pkg <- sub("^.*/", "", pkg)
    if (!nzchar(pkg)) return(TRUE)
    if (identical(pkg, "R")) {
      if (!is.na(ver) && getRversion() < package_version(ver)) {
        stop(sprintf("R >= %s is required (found %s)", ver, getRversion()))
      }
      return(TRUE)
    }
    if (!requireNamespace(pkg, quietly = TRUE)) return(FALSE)
    if (!is.na(ver) && utils::packageVersion(pkg) < package_version(ver)) return(FALSE)
    TRUE
  }

  all_specs <- c(raw_specs, extra_pkgs)
  missing <- !vapply(all_specs, check_spec, logical(1))
  if (any(missing)) {
    cat("Installing missing R dependencies:", paste(all_specs[missing], collapse = ", "), "\n")
    pak::pkg_install(
      c(
        "deps::.",
        "any::devtools",
        "any::rcmdcheck",
        "any::usethis",
        "any::roxygen2",
        "any::spelling",
        "any::rmarkdown",
        "any::styler",
        "any::covr",
        "any::gh",
        "any::sessioninfo"
      ),
      dependencies = c(
        "all",
        "Config/Needs/roxygen2",
        "Config/Needs/lint",
        "Config/Needs/website",
        "Config/Needs/check"
      ),
      upgrade = FALSE,
      ask = FALSE
    )
  } else {
    cat("All required R packages are already installed.\n")
  }
'

if [ -f "$REPO_ROOT/.gitmodules" ] && git -C "$REPO_ROOT" rev-parse --git-dir >/dev/null 2>&1; then
  git -C "$REPO_ROOT" submodule update --init --recursive
fi
