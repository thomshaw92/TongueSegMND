#!/usr/bin/env bash
set -euo pipefail

if [ $# -lt 3 ] || [ -z "${SLURM_ARRAY_TASK_ID:-}" ]; then
  echo "Usage: lats_task.sh LIST IMAGE.sif LATS_OPTIONS..." >&2
  echo "Run by lats_submit.sh as a Slurm array task; line SLURM_ARRAY_TASK_ID of LIST is the run." >&2
  exit 2
fi

list=$1 sif=$2
shift 2
i=$SLURM_ARRAY_TASK_ID
cpus=${SLURM_CPUS_PER_TASK:-1}

line=$(sed -n "${i}p" "$list")
[ -n "$line" ] || { echo "no line $i in $list" >&2; exit 2; }
IFS=$'\t' read -r -a f <<<"$line"
id=${f[0]} kind=${f[1]} out=${f[2]}
imgs=("${f[@]:3}")

echo "run: $id ($kind, ${#imgs[@]} session(s)), line $i of $list"
echo "host: $(hostname), cpus: $cpus, start: $(date '+%Y-%m-%d %H:%M:%S')"
printf 'image: %s\n' "${imgs[@]}"
echo "output: $out"

sha256() { if command -v sha256sum >/dev/null; then sha256sum "$1"; else shasum -a 256 "$1"; fi | cut -d' ' -f1; }
qa_labels() {
  local id=$1 qd=$2 sub=${1%%_*}
  if [ "$id" = "$sub" ]; then echo "$qd/$sub/anat/${sub}_space-sst_desc-qa_dseg.nii.gz"
  else echo "$qd/$sub/${id#*_}/anat/${id}_space-sst_desc-qa_dseg.nii.gz"; fi
}
qa_included() { local j=${1%.nii.gz}.json; [ -f "$j" ] && grep -q '"status": "done"' "$j" && grep -q '"decision": "include"' "$j"; }
qa_applied() {
  local j=${2%.nii.gz}.json
  # included as LATS left it: the sessions already carry these labels
  [ -e "$1/details/qa_applied.json" ] || { grep -q '"unchanged": true' "$j" 2>/dev/null; return; }
  grep -q "\"sha256\": \"$(sha256 "$2")\"" "$1/details/qa_applied.json" 2>/dev/null || return 1
  if [ -f "$j" ]; then grep -q "\"sidecar_sha256\": \"$(sha256 "$j")\"" "$1/details/qa_applied.json"
  else grep -q '"sidecar_sha256": null' "$1/details/qa_applied.json"; fi
}
arranged() { compgen -G "$1/*_flags.json" >/dev/null; }
finished() { arranged "$1" || [ -f "$1/details/qc/flags.json" ] || [ -f "$1/qc/flags.json" ]; }
case " $* " in *" --overwrite "*) ow=1 ;; *) ow=0 ;; esac
if [ "$ow" = 0 ] && finished "$out"; then
  if [ ! -f "$out/inputs.txt" ]; then echo "note: no inputs.txt in $out, sessions not checked"
  elif [ "$(cat "$out/inputs.txt")" != "$(printf '%s\n' "${imgs[@]}")" ]; then
    if [ -e "$out/details/qa_applied.json" ] || [ -e "$out/details/pre_qa" ]; then
      echo "sessions changed in a run that has been through QA, which LATS does not overwrite: move $out aside, rerun, and redo its QA" >&2
    else echo "sessions changed: resubmit just this line (--tasks) with --overwrite added to the LATS options after --: $out" >&2; fi
    exit 1
  fi
fi
qa_args=() want=
if [ -n "${LATS_QA_DIR:-}" ]; then
  qa_file=$(qa_labels "$id" "$LATS_QA_DIR")
  if [ ! -r "$qa_file" ] || ! qa_included "$qa_file"; then
    echo "no included QA labels for $id (labels with a record marked done, include), nothing to do: $qa_file"
    exit 0
  fi
  want=$qa_file
  if qa_applied "$out" "$qa_file" && arranged "$out"; then
    echo "QA labels already applied: $qa_file"
    exit 0
  fi
  qa_args=(--qa-labels "$qa_file")
  echo "qa labels: $qa_file"
elif [ "$ow" = 0 ] && arranged "$out"; then
  echo "already done, skipping: $out"
  exit 0
fi
for img in "${imgs[@]}"; do
  [ -r "$img" ] || { echo "cannot read image: $img" >&2; exit 1; }
done
given=("${imgs[@]}")
for k in "${!imgs[@]}"; do imgs[k]=$(readlink -f "${imgs[k]}"); done
[ -z "$want" ] || qa_args=(--qa-labels "$(readlink -f "$want")")
command -v apptainer >/dev/null || { echo "apptainer not found on PATH" >&2; exit 1; }
mkdir -p "$out"
if command -v flock >/dev/null; then
  exec 9>"$out/.lats.lock"
  rc=0; flock -n 9 || rc=$?
  if [ "$rc" = 1 ]; then echo "another task is running LATS in $out; not starting a second one" >&2; exit 1; fi
  [ "$rc" = 0 ] || echo "note: could not lock $out (flock exit code $rc), running without a lock"
fi

binds=
while read -r dir; do binds+="$dir:$dir:ro,"; done < <(for f in "${imgs[@]}" "${qa_args[@]:1}"; do dirname "$f"; done | sort -u)
binds+=$(dirname "$out")

export APPTAINERENV_OMP_NUM_THREADS=$cpus
export APPTAINERENV_MKL_NUM_THREADS=$cpus
export APPTAINERENV_OPENBLAS_NUM_THREADS=$cpus
export APPTAINERENV_NIPYPE_NO_ET=1
export APPTAINERENV_LATS_ATLAS_THREADS=$cpus

if [ "$ow" = 1 ] || ! finished "$out"; then
  [ ! -f "$out/inputs.txt" ] || cp "$out/inputs.txt" "$out/.inputs.txt.before"
  printf '%s\n' "${given[@]}" >"$out/inputs.txt"
fi
cmd=(apptainer run --cleanenv --bind "$binds" "$sif" -o "$out" -c MultiProc -j "$cpus" "$@" "${qa_args[@]}" "${imgs[@]}")
printf 'command:'
printf ' %q' "${cmd[@]}"
echo

rc=0
"${cmd[@]}" || rc=$?
echo "end: $(date '+%Y-%m-%d %H:%M:%S'), lats exit code $rc"
if [ "$rc" -ne 0 ] && [ -f "$out/.inputs.txt.before" ] && finished "$out"; then mv "$out/.inputs.txt.before" "$out/inputs.txt"; fi
rm -f "$out/.inputs.txt.before"
applied=yes
[ -z "$want" ] || qa_applied "$out" "$want" || applied=no
if [ "$rc" -ne 0 ] || ! arranged "$out" || [ "$applied" = no ]; then
  echo "FAILED: $id (lats exit code $rc; finished and arranged: $(arranged "$out" && echo yes || echo no)${want:+; QA labels applied: $applied})" >&2
  exit 1
fi
echo "done: $out"
