#!/usr/bin/env bash
# run_copy.sh <run directory parent> <script.R|script.sh> [arguments...]: runs a long job (calibration, a study) from a copy of
# its script, so that editing the script while it runs is harmless, and records which build produced the results.
#   - makes <parent>/<UTC time>_<commit>/, copies the script and the other *.R / *.sh files of its directory there, and runs the
#     copy from the current directory, holding a compute slot (compute_slot.sh); RUN_DIR is set to the new directory;
#   - writes RUN_DIR/run_info.txt first: commit, uncommitted edits, script, arguments, R version, the library bartMachine is
#     loaded from (R_LIBS, else the default), its version and build;
#   - if the default library is used, holds a shared lock on it, so scripts/install_all_language_packages.sh will not reinstall under the run.
# The output's last line is "RESULT run ok|fail <RUN_DIR> <exit code>".
set -uo pipefail
root="$(cd "$(dirname "$0")/../.." && pwd)"
parent="${1:?usage: run_copy.sh <run directory parent> <script> [arguments...]}"
script="${2:?usage: run_copy.sh <run directory parent> <script> [arguments...]}"
shift 2
commit="$(git -C "$root" rev-parse --short=12 HEAD)"
dirty="$( [ -z "$(git -C "$root" status --porcelain)" ] && echo no || echo yes)"
RUN_DIR="$parent/$(date -u +%Y%m%dT%H%M%SZ)_$commit"
mkdir -p "$RUN_DIR/code"; RUN_DIR="$(cd "$RUN_DIR" && pwd)"; export RUN_DIR
src_dir="$(cd "$(dirname "$script")" && pwd)"
cp "$script" "$RUN_DIR/code/"
for f in "$src_dir"/*.R "$src_dir"/*.sh; do [ -f "$f" ] && [ ! -e "$RUN_DIR/code/$(basename "$f")" ] && cp "$f" "$RUN_DIR/code/"; done
copy="$RUN_DIR/code/$(basename "$script")"
{
  echo "commit: $(git -C "$root" rev-parse HEAD)"
  echo "uncommitted_edits: $dirty"
  echo "started: $(date -u +%FT%TZ)"
  echo "script: $script"
  printf 'arguments:'; printf ' %q' "$@"; echo
  echo "R_LIBS: ${R_LIBS:-}"
  Rscript -e 'cat("R:", R.version.string, "\n")
    p <- tryCatch(find.package("bartMachine"), error = function(e) NA); cat("bartMachine_from:", p, "\n")
    if (!is.na(p)) { cat("bartMachine_version:", as.character(packageVersion("bartMachine")), "\n")
      s <- file.path(dirname(p), "bartMachine.source"); if (file.exists(s)) cat(paste0("library_", readLines(s)), sep = "\n")
      b <- tryCatch(suppressMessages(bartMachine::bart_machine_build_info()), error = function(e) NULL)
      if (!is.null(b)) cat("build:", paste(names(unlist(b)), unlist(b), sep = "=", collapse = " "), "\n") }' 2>/dev/null
} > "$RUN_DIR/run_info.txt"
case "$copy" in *.R) cmd=(Rscript "$copy" "$@") ;; *) cmd=(bash "$copy" "$@") ;; esac
if [ -z "${R_LIBS:-}" ]; then
  locks="${BARTMACHINE_SLOT_DIR:-/tmp/bartmachine-slots}"; mkdir -p "$locks"
  exec {lock}>>"$locks/default-lib.lock"; flock -s "$lock"
fi
"$root/scripts/dev/compute_slot.sh" "${cmd[@]}" 2>&1 | tee "$RUN_DIR/output.log"
rc="${PIPESTATUS[0]}"
echo "finished: $(date -u +%FT%TZ) exit $rc" >> "$RUN_DIR/run_info.txt"
echo "RESULT run $([ "$rc" = 0 ] && echo ok || echo fail) $RUN_DIR $rc"
exit "$rc"
