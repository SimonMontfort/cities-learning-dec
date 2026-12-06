#!/usr/bin/env bash
################################################################################
# run_pipeline.sh — run the whole cities-learning-dec pipeline in one go
#
# Usage (from anywhere):
#   script/run_pipeline.sh                  # run everything
#   script/run_pipeline.sh --list           # show the steps in run order
#   script/run_pipeline.sh --skip-training  # reuse existing clustering (skip 02, 03)
#   script/run_pipeline.sh --from 10        # resume at step 10
#   script/run_pipeline.sh --from 08 --to 11
#   script/run_pipeline.sh --only 12,13     # just these steps
#   script/run_pipeline.sh --dry-run        # print what would run, run nothing
#
# Steps run in DEPENDENCY order. This matches filename order except for 07,
# which reads the database workbook and therefore runs after it is built.
#
# Python steps use the conda env "cities-dec-main" (script/environment_dec_minimal.yml).
# Override with e.g.  PYTHON_CMD="/path/to/python" script/run_pipeline.sh
#
# Every step is logged to logs/pipeline_<timestamp>/<step>.log.
# The run stops at the first failing step; resume with --from <step>.
################################################################################

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
SCRIPT_DIR="$REPO_ROOT/script"
CONDA_ENV="${CONDA_ENV:-cities-dec-main}"
DB_XLSX="data/database/case_selection_and_literature.xlsx"

# id | kind | file | group | what it does
# Order matters: each step only needs outputs of steps above it.
STEPS=(
  "01|R|01_clean_data.R|prep|clean GHSL data, add climate variables"
  "02|py|02_find_best_params.py|training|autoencoder hyperparameter search (slow)"
  "03|py|03_DEC_training.py|training|train DEC, 50 runs x 9 cluster counts (very slow)"
  "04|py|04_clustering_assignments_4clusters.py|cluster|consensus cluster assignments"
  "05|py|05_stability_analysis.py|cluster|ensemble stability analysis"
  "06|R|06_plot_clustering_performance.R|cluster|clustering performance figure (figA2)"
  "08|R|08_small_island_identification.R|geo|identify small-island cities"
  "09|R|09_clean_IPCC_regions.R|geo|assign IPCC regions"
  "10|R|10_data_base_A.R|database|build database: city characteristics and types"
  "11|R|11_data_base_B.R|database|build database: case study literature"
  "11.1|R|11.1_attribute_vdem.R|governance|attribute V-Dem descriptors"
  "11.2|R|11.2_attribute_CCLW.R|governance|attribute CCLW descriptors"
  "11.3|R|11.3_attribute_c2c_NW_memb.R|governance|attribute city-network memberships"
  "12|R|12_analyse_results_8.R|analysis|main analysis and figures"
  "13|R|13_analyze_governance.R|analysis|governance figure (fig3)"
  "07|R|07_typology_validation.R|analysis|typology validation (figA1)"
  "14|R|14_compare_to_dev_stat.R|analysis|comparison to development status"
)

field() { echo "$1" | cut -d'|' -f"$2"; }

# ── arguments ─────────────────────────────────────────────────────────────────
FROM="" TO="" ONLY="" SKIP_TRAINING=0 DRY_RUN=0 LIST=0

usage() { sed -n '2,22p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'; }

while [ $# -gt 0 ]; do
  case "$1" in
    --from)          FROM="${2:?--from needs a step id}"; shift 2 ;;
    --to)            TO="${2:?--to needs a step id}"; shift 2 ;;
    --only)          ONLY="${2:?--only needs step ids, e.g. 12,13}"; shift 2 ;;
    --skip-training) SKIP_TRAINING=1; shift ;;
    --dry-run)       DRY_RUN=1; shift ;;
    --list)          LIST=1; shift ;;
    -h|--help)       usage; exit 0 ;;
    *) echo "Unknown option: $1" >&2; usage >&2; exit 2 ;;
  esac
done

if [ "$LIST" -eq 1 ]; then
  printf '%-5s %-11s %-42s %s\n' "STEP" "GROUP" "SCRIPT" "DESCRIPTION"
  for s in "${STEPS[@]}"; do
    printf '%-5s %-11s %-42s %s\n' "$(field "$s" 1)" "$(field "$s" 4)" "$(field "$s" 3)" "$(field "$s" 5)"
  done
  exit 0
fi

known_step() {
  local s
  for s in "${STEPS[@]}"; do [ "$(field "$s" 1)" = "$1" ] && return 0; done
  return 1
}
for id in $FROM $TO $(echo "$ONLY" | tr ',' ' '); do
  known_step "$id" || { echo "Unknown step id: $id (see --list)" >&2; exit 2; }
done

# ── select steps ──────────────────────────────────────────────────────────────
SELECTED=()
started=0; [ -z "$FROM" ] && started=1
for s in "${STEPS[@]}"; do
  id="$(field "$s" 1)"
  [ "$id" = "$FROM" ] && started=1
  if [ "$started" -eq 1 ]; then
    keep=1
    if [ -n "$ONLY" ]; then
      case ",$ONLY," in *",$id,"*) ;; *) keep=0 ;; esac
    fi
    if [ "$SKIP_TRAINING" -eq 1 ] && [ "$(field "$s" 4)" = "training" ]; then keep=0; fi
    [ "$keep" -eq 1 ] && SELECTED+=("$s")
  fi
  if [ "$id" = "$TO" ]; then break; fi
done

[ "${#SELECTED[@]}" -gt 0 ] || { echo "No steps selected." >&2; exit 2; }

cd "$REPO_ROOT"

echo "Repo root: $REPO_ROOT"
echo "Steps to run (${#SELECTED[@]}):"
for s in "${SELECTED[@]}"; do
  printf '  %-5s %-42s %s\n' "$(field "$s" 1)" "$(field "$s" 3)" "$(field "$s" 5)"
done
[ "$DRY_RUN" -eq 1 ] && { echo "(dry run, nothing executed)"; exit 0; }

# ── preflight ─────────────────────────────────────────────────────────────────
need_r=0; need_py=0
for s in "${SELECTED[@]}"; do
  case "$(field "$s" 2)" in R) need_r=1 ;; py) need_py=1 ;; esac
  [ -f "$SCRIPT_DIR/$(field "$s" 3)" ] || { echo "Missing script: script/$(field "$s" 3)" >&2; exit 1; }
done

# Data is stored in git LFS; without `git lfs pull` the files are tiny text pointers.
# (grep exits non-zero when nothing matches, which is the good case: hence || true)
lfs_pointers="$( { find data -type f -size -2 -exec grep -l '^version https://git-lfs' {} + 2>/dev/null || true; } | wc -l | tr -d ' ')"
if [ "$lfs_pointers" -gt 0 ]; then
  echo "ERROR: $lfs_pointers files under data/ are git-LFS pointers, not real data." >&2
  echo "       Run 'git lfs install && git lfs pull' first." >&2
  exit 1
fi

if [ "$need_r" -eq 1 ]; then
  command -v Rscript >/dev/null || { echo "ERROR: Rscript not found on PATH." >&2; exit 1; }
fi

PY=()
if [ "$need_py" -eq 1 ]; then
  if [ -n "${PYTHON_CMD:-}" ]; then
    # shellcheck disable=SC2206
    PY=($PYTHON_CMD)
  elif command -v conda >/dev/null && conda env list | awk '{print $1}' | grep -qx "$CONDA_ENV"; then
    PY=(conda run --no-capture-output -n "$CONDA_ENV" python)
  else
    echo "ERROR: conda env '$CONDA_ENV' not found. Create it with" >&2
    echo "         conda env create -f script/environment_dec_minimal.yml" >&2
    echo "       or point PYTHON_CMD at a python that has the dependencies." >&2
    exit 1
  fi
fi

# ── runners ───────────────────────────────────────────────────────────────────
# Each script sets its own working directory to the repo root.

run_r()  { Rscript --vanilla "$1"; }
run_py() { PYTHONUNBUFFERED=1 "${PY[@]}" "$1"; }

fmt_duration() { printf '%dh%02dm%02ds' $(($1 / 3600)) $(($1 % 3600 / 60)) $(($1 % 60)); }

# ── run ───────────────────────────────────────────────────────────────────────
LOG_DIR="$REPO_ROOT/logs/pipeline_$(date +%Y%m%d_%H%M%S)"
mkdir -p "$LOG_DIR"
echo "Logs: $LOG_DIR"

pipeline_start=$SECONDS
n=0
for s in "${SELECTED[@]}"; do
  n=$((n + 1))
  id="$(field "$s" 1)"; kind="$(field "$s" 2)"; file="$(field "$s" 3)"
  log="$LOG_DIR/$(printf '%02d' "$n")_${file%.*}.log"

  echo
  echo "════ [$n/${#SELECTED[@]}] step $id: $file  ($(date +%H:%M:%S)) ════"

  # 10_data_base_A.R creates the workbook with overwrite = FALSE, so it refuses
  # to run while an old workbook exists. Move the old one aside (kept as backup).
  if [ "$id" = "10" ] && [ -f "$DB_XLSX" ]; then
    mv -f "$DB_XLSX" "${DB_XLSX%.xlsx}.previous.xlsx"
    echo "Moved existing workbook to ${DB_XLSX%.xlsx}.previous.xlsx"
  fi

  step_start=$SECONDS
  status=0
  if [ "$kind" = "R" ]; then
    run_r "script/$file" 2>&1 | tee "$log" || status=$?
  else
    run_py "script/$file" 2>&1 | tee "$log" || status=$?
  fi

  if [ "$status" -ne 0 ]; then
    echo
    echo "✗ step $id FAILED after $(fmt_duration $((SECONDS - step_start))) (exit $status)"
    echo "  log:    $log"
    echo "  resume: script/run_pipeline.sh --from $id"
    exit "$status"
  fi
  echo "✓ step $id done in $(fmt_duration $((SECONDS - step_start)))"
done

echo
echo "Pipeline finished: ${#SELECTED[@]} steps in $(fmt_duration $((SECONDS - pipeline_start)))."
