#!/usr/bin/env bash
# First calibration of the private project1 basin (issue #20), on the machine with its data.
#
#   tools/calibrate_project1.sh PATH/TO/project1 [OUTPUT_DIR] [extra calibrate-basin options]
#
# PATH/TO/project1 is the legacy project folder (ArcView/ASCii, Model/Input with P.txt,
# PET.txt, Q.txt for 1999-2009 and P_2.txt, PET_2.txt, Q_2.txt for 2010-2014).
# OUTPUT_DIR defaults to testbasins/project1/calibration next to this repository.
# Nothing is written into the project folder and nothing here is committed.
#
# Environment: RFFM_WETSPA_BIN (the wetspa executable; default: PATH or build/wetspa),
# WORKERS (parallel model runs, default 2), BUDGET (semi-distributed runs, default 300).
# Example of a quick trial first:
#   BUDGET=20 tools/calibrate_project1.sh ../project1 /tmp/p1-trial --trajectories 2 --semi-only
set -euo pipefail

if [[ $# -lt 1 ]]; then
  sed -n '2,15p' "$0" | sed 's/^# \{0,1\}//'
  exit 1
fi
project=$1
here=$(cd "$(dirname "$0")/.." && pwd)
out=${2:-$here/../testbasins/project1/calibration}
shift $(( $# >= 2 ? 2 : 1 ))

command -v rffm-wetspa >/dev/null || {
  echo "rffm-wetspa not found: pip install -e python (in $here)" >&2
  exit 1
}
mkdir -p "$out"
rffm-wetspa import-legacy "$project" -o "$out/project1.json" --output-dir "$out/runs"
rffm-wetspa calibrate-basin "$out/project1.json" -o "$out" \
  --validation-suffix _2 --warmup-days 365 \
  --method dds --objective nse --budget "${BUDGET:-300}" \
  --trajectories 10 --workers "${WORKERS:-2}" "$@"
echo "Report: $out/report.md"
