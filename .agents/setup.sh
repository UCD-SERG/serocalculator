#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
APT_UPDATED=0

TMP_BASHRC=""
TMP_KEY=""
TMP_LIST=""
TMP_QUARTO=""
TMPDIR_AIR=""
TMP_RPROFILE=""
TMP_P3M_BLOCK=""

cleanup() {
  if [ -n "${TMP_BASHRC:-}" ]; then rm -f "$TMP_BASHRC"; fi
  if [ -n "${TMP_KEY:-}" ]; then rm -f "$TMP_KEY"; fi
  if [ -n "${TMP_LIST:-}" ]; then rm -f "$TMP_LIST"; fi
  if [ -n "${TMP_QUARTO:-}" ]; then rm -f "$TMP_QUARTO"; fi
  if [ -n "${TMPDIR_AIR:-}" ]; then rm -rf "$TMPDIR_AIR"; fi
  if [ -n "${TMP_RPROFILE:-}" ]; then rm -f "$TMP_RPROFILE"; fi
  if [ -n "${TMP_P3M_BLOCK:-}" ]; then rm -f "$TMP_P3M_BLOCK"; fi
}
trap cleanup EXIT

ensure_sudo() {
  if [ "$(id -u)" -ne 0 ]; then
    if ! command -v sudo >/dev/null 2>&1; then
      echo "Error: non-root execution requires sudo, which is not installed." >&2
      exit 1
    fi
    if ! sudo -n true 2>/dev/null; then
      echo "Error: passwordless sudo is required for non-interactive setup." >&2
      exit 1
    fi
  fi
}

run_root() {
  if [ "$(id -u)" -ne 0 ]; then
    sudo -n "$@"
  else
    "$@"
  fi
}

# Strip non-interactive early-return guard from ~/.bashrc so PATH/env exports
# apply in non-interactive shells that source ~/.bashrc via BASH_ENV.
setup_bashrc() {
  local bashrc_path="$HOME/.bashrc"
  if [ -f "$bashrc_path" ]; then
    TMP_BASHRC="$(mktemp)"
    awk '
      BEGIN { in_guard = 0; buf = "" }
      /^[[:space:]]*case[[:space:]]+(\$[-]|"\$[-]")([[:space:]]+in)?([[:space:]]|$)/ {
        if ($0 ~ /esac[[:space:]]*(#.*)?$/) {
          if ($0 ~ /return/) {
            next
          }
          print
          next
        }
        in_guard = 1
        buf = $0 "\n"
        next
      }
      in_guard {
        buf = buf $0 "\n"
        if ($0 ~ /^[[:space:]]*esac([[:space:]]|;|$)/) {
          if (buf !~ /return/) {
            printf "%s", buf
          }
          in_guard = 0
          buf = ""
        }
        next
      }
      { print }
      END {
        if (in_guard && buf != "") {
          printf "%s", buf
        }
      }
    ' "$bashrc_path" > "$TMP_BASHRC"
    if ! cmp -s "$bashrc_path" "$TMP_BASHRC"; then
      cat "$TMP_BASHRC" > "$bashrc_path"
    fi
    rm -f "$TMP_BASHRC"
    TMP_BASHRC=""
  else
    touch "$bashrc_path"
  fi

  if [ -s "$bashrc_path" ] && [ -n "$(tail -c 1 "$bashrc_path")" ]; then
    printf '\n' >> "$bashrc_path"
  fi
  if ! grep -qxF 'export PATH="/usr/local/bin:$PATH"' "$bashrc_path"; then
    printf '%s\n' 'export PATH="/usr/local/bin:$PATH"' >> "$bashrc_path"
  fi
  case ":$PATH:" in
    *:/usr/local/bin:*) ;;
    *) export PATH="/usr/local/bin:$PATH" ;;
  esac
}

setup_apt_packages() {
  local -a apt_packages=(
    ca-certificates
    curl
    gnupg
    dirmngr
    apt-transport-https
    jq
    git
    r-base
    r-base-dev
    build-essential
    gfortran
    pkg-config
    cmake
    libcurl4-openssl-dev
    libssl-dev
    libxml2-dev
    libuv1-dev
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

  local missing_apt=0
  local pkg
  for pkg in "${apt_packages[@]}"; do
    if ! dpkg-query -W -f='${Status}\n' "$pkg" 2>/dev/null | grep -qx 'install ok installed'; then
      missing_apt=1
      break
    fi
  done

  if [ "$missing_apt" -eq 1 ] || [ ! -f /etc/apt/sources.list.d/cran-r.list ]; then
    run_root env DEBIAN_FRONTEND=noninteractive NEEDRESTART_MODE=a apt-get update
    APT_UPDATED=1
    run_root env DEBIAN_FRONTEND=noninteractive NEEDRESTART_MODE=a apt-get install -y --no-install-recommends \
      ca-certificates curl gnupg dirmngr apt-transport-https jq

    if [ ! -f /etc/apt/sources.list.d/cran-r.list ]; then
      local os_id="" os_id_like="" codename="" os_info=""
      if [ -r /etc/os-release ]; then
        os_info="$(
          . /etc/os-release
          printf '%s|%s|%s\n' "${ID:-}" "${ID_LIKE:-}" "${UBUNTU_CODENAME:-${VERSION_CODENAME:-}}"
        )"
        IFS='|' read -r os_id os_id_like codename <<< "$os_info"
      fi
      case " $os_id $os_id_like " in
        *" ubuntu "*) ;;
        *)
          echo "Unsupported OS for Ubuntu CRAN apt repository (ID=$os_id, ID_LIKE=$os_id_like)." >&2
          exit 1
          ;;
      esac
      if [ -z "$codename" ]; then
        echo "Could not determine Ubuntu codename from /etc/os-release." >&2
        exit 1
      fi

      TMP_KEY="$(mktemp)"
      curl -fsSL https://cloud.r-project.org/bin/linux/ubuntu/marutter_pubkey.asc -o "$TMP_KEY"
      run_root install -d -m 0755 /etc/apt/keyrings
      run_root install -m 0644 "$TMP_KEY" /etc/apt/keyrings/cran_ubuntu_key.asc
      rm -f "$TMP_KEY"
      TMP_KEY=""

      TMP_LIST="$(mktemp)"
      printf 'deb [signed-by=/etc/apt/keyrings/cran_ubuntu_key.asc] https://cloud.r-project.org/bin/linux/ubuntu %s-cran40/\n' \
        "$codename" > "$TMP_LIST"
      run_root install -m 0644 "$TMP_LIST" /etc/apt/sources.list.d/cran-r.list
      rm -f "$TMP_LIST"
      TMP_LIST=""

      if ! run_root env DEBIAN_FRONTEND=noninteractive NEEDRESTART_MODE=a apt-get update; then
        run_root rm -f /etc/apt/sources.list.d/cran-r.list
        exit 1
      fi
      APT_UPDATED=1
    fi

    run_root env DEBIAN_FRONTEND=noninteractive NEEDRESTART_MODE=a apt-get install -y --no-install-recommends "${apt_packages[@]}"
  fi
}

# Fail fast if installed R does not satisfy DESCRIPTION's R version requirement.
check_r_version() {
  env R_LIBS_USER="" Rscript --vanilla -e '
    dcf <- read.dcf("DESCRIPTION")
    if ("Depends" %in% colnames(dcf)) {
      specs <- trimws(unlist(strsplit(dcf[1, "Depends"], ",(?![^()]*\\))", perl = TRUE)))
      r_specs <- specs[grepl("^R[[:space:]]*\\(", specs)]
      for (sp in r_specs) {
        inner <- sub("^[^(]*\\(([^)]*)\\).*$", "\\1", sp)
        for (cl in trimws(unlist(strsplit(inner, ",")))) {
          m <- regexec("^(>=|<=|==|!=|>|<)[[:space:]]*(.+)$", cl)
          parts <- regmatches(cl, m)[[1]]
          if (length(parts) == 3L) {
            op <- match.fun(parts[2L])
            if (!op(getRversion(), package_version(parts[3L]))) {
              stop(sprintf("R %s %s is required (found %s)", parts[2L], parts[3L], getRversion()))
            }
          }
        }
      }
    }
  '
}

setup_quarto() {
  if command -v quarto >/dev/null 2>&1; then
    return 0
  fi

  local arch quarto_url
  arch="$(dpkg --print-architecture)"
  quarto_url="$(curl -fsSL https://quarto.org/docs/download/_download.json \
    | jq -r --arg arch "$arch" 'first(.assets[] | select(.name | endswith("linux-" + $arch + ".deb")) | .download_url) // empty')"
  case "$quarto_url" in
    https://*) ;;
    *)
      echo "Failed to resolve a valid https:// Quarto download URL for architecture: $arch (got: ${quarto_url:-empty})" >&2
      exit 1
      ;;
  esac

  if [ "$APT_UPDATED" -eq 0 ]; then
    run_root env DEBIAN_FRONTEND=noninteractive NEEDRESTART_MODE=a apt-get update
    APT_UPDATED=1
  fi
  TMP_QUARTO="$(mktemp /tmp/quarto.XXXXXX.deb)"
  curl -fsSL "$quarto_url" -o "$TMP_QUARTO"
  chmod 0644 "$TMP_QUARTO"
  run_root env DEBIAN_FRONTEND=noninteractive NEEDRESTART_MODE=a apt-get install -y --no-install-recommends "$TMP_QUARTO"
  rm -f "$TMP_QUARTO"
  TMP_QUARTO=""
}

setup_air() {
  if command -v air >/dev/null 2>&1; then
    return 0
  fi

  local air_target="" air_bin=""
  case "$(uname -m)" in
    x86_64)  air_target="x86_64-unknown-linux-gnu" ;;
    aarch64) air_target="aarch64-unknown-linux-gnu" ;;
  esac
  if [ -z "$air_target" ]; then
    echo "Warning: skipping air install on unsupported architecture: $(uname -m)" >&2
    return 0
  fi

  TMPDIR_AIR="$(mktemp -d)"
  curl -fsSL "https://github.com/posit-dev/air/releases/latest/download/air-${air_target}.tar.gz" \
    | tar -xz -C "$TMPDIR_AIR"
  air_bin="$(find "$TMPDIR_AIR" \( -type f -o -type l \) -name air -print -quit)"
  if [ -z "$air_bin" ] || [ ! -x "$air_bin" ]; then
    echo "Failed to locate executable air binary in downloaded archive" >&2
    exit 1
  fi
  run_root install -m 0755 "$air_bin" /usr/local/bin/air
  rm -rf "$TMPDIR_AIR"
  TMPDIR_AIR=""
}

# Make the site library writable by the active user so non-interactive installs
# and `R --vanilla` (`R CMD check`) share one library without personal-lib prompts,
# and configure P3M binary repositories in Rprofile.site.
setup_rprofile_site() {
  local r_site_lib r_etc_dir rprofile_site
  r_site_lib="$(Rscript --vanilla -e 'if (length(.Library.site) && !is.na(.Library.site[1L]) && nzchar(.Library.site[1L])) cat(.Library.site[1L])')"
  if [ -z "$r_site_lib" ]; then
    r_site_lib="/usr/local/lib/R/site-library"
  fi
  run_root mkdir -p "$r_site_lib"
  run_root chown -R "$(id -u):$(id -g)" "$r_site_lib"

  r_etc_dir="$(Rscript --vanilla -e 'cat(R.home("etc"))')"
  rprofile_site="$(readlink -f "$r_etc_dir/Rprofile.site")"

  TMP_P3M_BLOCK="$(mktemp)"
  cat > "$TMP_P3M_BLOCK" <<'EOF'
# BEGIN serocalculator-p3m-config
local({
  os_lines <- tryCatch(readLines("/etc/os-release", warn = FALSE), error = function(e) character())
  codename <- ""
  for (key in c("UBUNTU_CODENAME", "VERSION_CODENAME")) {
    m <- grep(paste0("^", key, "="), os_lines, value = TRUE)
    pat <- paste0("^", key, '=[\"\x27]?([A-Za-z0-9._-]+)[\"\x27]?[[:space:]]*(?:#.*)?$')
    if (length(m) && grepl(pat, m[1L], perl = TRUE)) {
      codename <- sub(pat, "\\1", m[1L], perl = TRUE)
      break
    }
  }
  if (nzchar(codename)) {
    r <- getOption("repos")
    if (is.null(r)) r <- character()
    r["CRAN"] <- sprintf("https://packagemanager.posit.co/cran/__linux__/%s/latest", codename)
    options(
      repos = r,
      HTTPUserAgent = sprintf(
        "R/%s R (%s)",
        getRversion(),
        paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"])
      ),
      Ncpus = max(1L, parallel::detectCores(logical = TRUE), na.rm = TRUE)
    )
  }
})
# END serocalculator-p3m-config
EOF

  TMP_RPROFILE="$(mktemp)"
  if [ -f "$rprofile_site" ]; then
    awk '
      /^# BEGIN serocalculator-p3m-config$/ { skip = 1; next }
      /^# END serocalculator-p3m-config$/ { skip = 0; next }
      !skip { print }
    ' "$rprofile_site" > "$TMP_RPROFILE"
  fi
  if [ -s "$TMP_RPROFILE" ] && [ -n "$(tail -c 1 "$TMP_RPROFILE")" ]; then
    printf '\n' >> "$TMP_RPROFILE"
  fi
  cat "$TMP_P3M_BLOCK" >> "$TMP_RPROFILE"
  if [ ! -f "$rprofile_site" ] || ! cmp -s "$rprofile_site" "$TMP_RPROFILE"; then
    run_root install -d -m 0755 "$(dirname "$rprofile_site")"
    run_root install -m 0644 "$TMP_RPROFILE" "$rprofile_site"
  fi
  rm -f "$TMP_RPROFILE" "$TMP_P3M_BLOCK"
  TMP_RPROFILE=""
  TMP_P3M_BLOCK=""
}

setup_r_packages() {
  env R_LIBS_USER="" Rscript -e '
    if (!is.list(suppressWarnings(utils::packageDescription("pak")))) {
      options(warn = 2)
      install.packages("pak")
    }
    if (!is.list(suppressWarnings(utils::packageDescription("pak")))) {
      stop("Failed to install pak")
    }
  '

  env R_LIBS_USER="" Rscript -e '
    dcf <- read.dcf("DESCRIPTION")
    needs_fields <- grep("^Config/Needs/", colnames(dcf), value = TRUE)
    dep_fields <- intersect(c("Depends", "Imports", "Suggests", "LinkingTo"), colnames(dcf))
    fields <- unique(c(dep_fields, needs_fields))

    split_field <- function(val) {
      if (is.na(val) || !nzchar(trimws(val))) return(character())
      items <- trimws(gsub("[[:space:]]+", " ", unlist(strsplit(val, ",(?![^()]*\\))", perl = TRUE))))
      items[nzchar(items)]
    }

    raw_specs <- unlist(lapply(fields, function(f) split_field(dcf[1, f])), use.names = FALSE)
    remotes_raw <- if ("Remotes" %in% colnames(dcf)) split_field(dcf[1, "Remotes"]) else character()

    parse_remote <- function(spec) {
      s <- trimws(spec)
      pkg_override <- NA_character_
      if (grepl("^[A-Za-z][A-Za-z0-9.]*[[:space:]]*=", s)) {
        pkg_override <- trimws(sub("=.*$", "", s))
        s <- trimws(sub("^[^=]+=", "", s))
      }
      rtype <- ""
      if (grepl("^[A-Za-z0-9_.-]+::", s)) {
        rtype <- tolower(sub("::.*$", "", s))
        s <- sub("^[A-Za-z0-9_.-]+::", "", s)
      }
      if (!nzchar(rtype) && !grepl("/", s, fixed = TRUE)) {
        pkg_part <- sub("@.*$", "", s)
        pkg <- if (!is.na(pkg_override) && nzchar(pkg_override)) pkg_override else pkg_part
        return(list(pkg = pkg, github = NULL))
      }
      if (nzchar(rtype) && rtype %in% c("cran", "standard", "any", "bioc")) {
        pkg_part <- sub("^.*/", "", sub("@.*$", "", s))
        pkg <- if (!is.na(pkg_override) && nzchar(pkg_override)) pkg_override else pkg_part
        return(list(pkg = pkg, github = NULL))
      }
      if (!rtype %in% c("", "github")) {
        if (!is.na(pkg_override) && nzchar(pkg_override)) {
          return(list(pkg = pkg_override, github = NULL))
        }
        clean <- sub("([@#?].*)$", "", s)
        pkg_guess <- sub("^.*/", "", sub("/+$", "", clean))
        pkg_guess <- sub("\\.git$|\\.tar\\.(gz|bz2|xz)$|\\.tgz$|\\.zip$", "", pkg_guess)
        pkg_guess <- sub("_[0-9].*$", "", pkg_guess)
        return(list(pkg = pkg_guess, github = NULL))
      }
      ref <- NA_character_
      pr <- NA_character_
      if (grepl("@", s, fixed = TRUE)) {
        ref <- sub("^.*@", "", s)
        s <- sub("@.*$", "", s)
      } else if (grepl("#", s, fixed = TRUE)) {
        pr <- sub("^.*#", "", s)
        s <- sub("#.*$", "", s)
      }
      parts <- strsplit(s, "/", fixed = TRUE)[[1]]
      if (length(parts) < 2L || !nzchar(parts[1L]) || !nzchar(parts[2L])) {
        pkg <- if (!is.na(pkg_override) && nzchar(pkg_override)) pkg_override else s
        return(list(pkg = pkg, github = NULL))
      }
      owner <- parts[1L]
      repo <- parts[2L]
      pkg <- if (!is.na(pkg_override) && nzchar(pkg_override)) pkg_override else repo
      gh_ref <- if (!is.na(ref) && !identical(ref, "*release")) ref else NA_character_
      list(pkg = pkg, github = list(owner = owner, repo = repo, ref = gh_ref, pr = pr))
    }

    remote_map <- list()
    for (rs in c(raw_specs, remotes_raw)) {
      base_rs <- trimws(sub("\\([^)]*\\).*$", "", rs))
      rem <- parse_remote(base_rs)
      if (!is.null(rem$github) && nzchar(rem$pkg)) remote_map[[rem$pkg]] <- rem$github
    }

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
      constraints <- character()
      if (grepl("\\([^)]*\\)", spec)) {
        inner <- sub("^[^(]*\\(([^)]*)\\).*$", "\\1", spec)
        constraints <- trimws(unlist(strsplit(inner, ",")))
        constraints <- constraints[nzchar(constraints)]
      }
      base_spec <- trimws(sub("\\([^)]*\\).*$", "", spec))
      rem <- parse_remote(base_spec)
      pkg <- rem$pkg
      if (!nzchar(pkg)) return(FALSE)
      if (identical(pkg, "R")) return(TRUE)

      desc <- suppressWarnings(utils::packageDescription(pkg))
      if (!is.list(desc)) return(FALSE)

      for (cl in constraints) {
        m <- regexec("^(>=|<=|==|!=|>|<)[[:space:]]*(.+)$", cl)
        parts <- regmatches(cl, m)[[1]]
        if (length(parts) != 3L) return(FALSE)
        op <- match.fun(parts[2L])
        if (!op(package_version(desc$Version), package_version(parts[3L]))) return(FALSE)
      }

      expected_rem <- remote_map[[pkg]]
      if (!is.null(expected_rem)) {
        if (!identical(desc$RemoteType, "github")) return(FALSE)
        if (!identical(tolower(desc$RemoteUsername), tolower(expected_rem$owner))) return(FALSE)
        if (!identical(tolower(desc$RemoteRepo), tolower(expected_rem$repo))) return(FALSE)
        if (!is.na(expected_rem$ref)) {
          if (!identical(desc$RemoteRef, expected_rem$ref) && !identical(desc$RemoteSha, expected_rem$ref)) {
            return(FALSE)
          }
        }
      }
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
        dependencies = c("all", needs_fields),
        upgrade = FALSE,
        ask = FALSE
      )
    } else {
      cat("All required R packages are already installed.\n")
    }
  '
}

setup_submodules() {
  if [ -f "$REPO_ROOT/.gitmodules" ] && [ -e "$REPO_ROOT/.git" ]; then
    git -C "$REPO_ROOT" submodule update --init --recursive
  fi
}

main() {
  cd "$REPO_ROOT"
  ensure_sudo
  setup_bashrc
  setup_apt_packages
  check_r_version
  setup_quarto
  setup_air
  setup_rprofile_site
  setup_r_packages
  setup_submodules
}

main "$@"
