import os
import shutil
import stat
import subprocess
from pathlib import Path

import pytest

HPC = Path(__file__).resolve().parents[1] / "hpc"


def _bash_ok(b):
    v = subprocess.run([b, "-c", "echo ${BASH_VERSINFO[0]} ${BASH_VERSINFO[1]}"],
                       capture_output=True, text=True).stdout.split()
    return (int(v[0]), int(v[1])) >= (4, 4)


BASH = next((b for b in (shutil.which("bash"), "/opt/homebrew/bin/bash", "/usr/local/bin/bash")
             if b and Path(b).is_file() and _bash_ok(b)), None)
if not BASH:
    if os.environ.get("LATS_REQUIRE_ANTS") == "1":
        pytest.fail("needs bash 4.4 or newer (LATS_REQUIRE_ANTS=1)", pytrace=False)
    pytest.skip("needs bash 4.4 or newer", allow_module_level=True)

SBATCH = """#!/usr/bin/env bash
printf '%s\\n' "$@" > "$STUB_LOG"
echo 4242
"""

APPTAINER = """#!/usr/bin/env bash
printf '%s\\n' "$@" > "$STUB_LOG"
while [ $# -gt 0 ]; do
  if [ "$1" = -o ]; then out=$2; fi
  if [ "$1" = --qa-labels ]; then qa=$2; fi
  shift
done
[ "$STUB_MODE" != refuse ] || exit 1
if [ "$STUB_MODE" = ok ]; then
  mkdir -p "$out/details/stats" "$out/details/qc"; echo x > "$out/details/stats/volumes.csv"; echo {} > "$out/details/qc/flags.json"
  echo {} > "$out/$(basename "$out")_flags.json"
  if [ -n "${qa:-}" ]; then
    h() { (sha256sum "$1" 2>/dev/null || shasum -a 256 "$1") | cut -d' ' -f1; }
    j=${qa%.nii.gz}.json
    printf '{"sha256": "%s", "sidecar_sha256": "%s"}\\n' "$(h "$qa")" "$(h "$j")" > "$out/details/qa_applied.json"
  fi
fi
"""


FLOCK = """#!/usr/bin/env bash
exit "${STUB_FLOCK:-0}"
"""


def _touch(p):
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_bytes(b"")


@pytest.fixture
def bids(tmp_path):
    b = tmp_path / "bids"
    for rel in [
        "sub-01/ses-01/anat/sub-01_ses-01_T1w.nii.gz",
        "sub-01/ses-02/anat/sub-01_ses-02_T1w.nii.gz",
        "sub-02/ses-01/anat/sub-02_ses-01_T1w.nii.gz",
        "sub-03/ses-02/anat/sub-03_ses-02_T1w.nii.gz",
        "sub-04/ses-01/anat/sub-04_ses-01_acq-a_T1w.nii.gz",
        "sub-04/ses-01/anat/sub-04_ses-01_acq-b_T1w.nii.gz",
        "sub-04/ses-02/anat/sub-04_ses-02_acq-a_T1w.nii.gz",
        "sub-05/anat/sub-05_T1w.nii.gz",
        "sub-06/ses-10/anat/sub-06_ses-10_T1w.nii.gz",
        "sub-06/ses-2/anat/sub-06_ses-2_T1w.nii.gz",
        "sub-06/ses-01/anat/sub-06_ses-01_T1w.nii.gz",
        "sub-07/ses-01/anat/sub-07_ses-01_T2w.nii.gz",
        "derivatives/lats/README",
    ]:
        _touch(b / rel)
    return b


@pytest.fixture
def env(tmp_path):
    stubs = tmp_path / "stubs"
    stubs.mkdir()
    for name, body in {"sbatch": SBATCH, "apptainer": APPTAINER, "flock": FLOCK}.items():
        p = stubs / name
        p.write_text(body)
        p.chmod(p.stat().st_mode | stat.S_IEXEC)
    e = dict(os.environ)
    e["PATH"] = f"{stubs}:{Path(BASH).parent}:{e['PATH']}"
    e["STUB_LOG"] = str(tmp_path / "stub.log")
    return e


def _run(script, *args, env, cwd, extra_env=None, ok=True):
    r = subprocess.run([str(HPC / script), *map(str, args)], cwd=cwd, capture_output=True,
                       text=True, env={**env, **(extra_env or {})})
    if ok:
        assert r.returncode == 0, r.stderr
    return r


def _rows(p):
    return [line.split("\t") for line in Path(p).read_text().splitlines()]


def test_lists_default(bids, env, tmp_path):
    _run("lats_make_lists.sh", "-b", bids, "-o", "lists", env=env, cwd=tmp_path)
    d = (bids / "derivatives" / "lats").resolve()
    longi = _rows(tmp_path / "lists/longitudinal.tsv")
    assert [r[0] for r in longi] == ["sub-01", "sub-06"]
    assert longi[0][1:3] == ["longitudinal", str(d / "longitudinal/sub-01")]
    assert [Path(x).name for x in longi[1][3:]] == [
        "sub-06_ses-01_T1w.nii.gz", "sub-06_ses-2_T1w.nii.gz", "sub-06_ses-10_T1w.nii.gz"]
    cross = _rows(tmp_path / "lists/cross-sectional.tsv")
    assert [r[:3] for r in cross] == [
        ["sub-02_ses-01", "cross-sectional", str(d / "cross-sectional/sub-02_ses-01")]]
    excl = (tmp_path / "lists/excluded.tsv").read_text()
    for s in ["sub-03", "sub-04\tses-01\t2 matching images", "sub-05\t-\tno ses-*", "sub-07"]:
        assert s in excl
    summary = (tmp_path / "lists/summary.txt").read_text()
    assert "longitudinal runs: 2" in summary and "cross-sectional runs (ses-01, --cross single): 1" in summary


def test_lists_options(bids, env, tmp_path):
    _run("lats_make_lists.sh", "-b", bids, "-o", "a", "--multi", "first", "--cross", "all",
         env=env, cwd=tmp_path)
    longi = _rows(tmp_path / "a/longitudinal.tsv")
    assert [r[0] for r in longi] == ["sub-01", "sub-04", "sub-06"]
    assert Path(longi[1][3]).name == "sub-04_ses-01_acq-a_T1w.nii.gz"
    assert [r[0] for r in _rows(tmp_path / "a/cross-sectional.tsv")] == [
        "sub-01_ses-01", "sub-02_ses-01", "sub-04_ses-01", "sub-06_ses-01"]

    _run("lats_make_lists.sh", "-b", bids, "-o", "b", "-p", "sub-06,01", "--max-sessions", "2",
         "--acq", "a", env=env, cwd=tmp_path)
    assert _rows(tmp_path / "b/longitudinal.tsv") == []
    _run("lats_make_lists.sh", "-b", bids, "-o", "c", "-p", "06", "--max-sessions", "2",
         env=env, cwd=tmp_path)
    assert len(_rows(tmp_path / "c/longitudinal.tsv")[0][3:]) == 2
    assert "ses-10\tbeyond --max-sessions 2" in (tmp_path / "c/excluded.tsv").read_text()

    done = bids / "derivatives/lats/longitudinal/sub-01/sub-01_flags.json"
    done.parent.mkdir(parents=True)
    (done.parent / "qc").mkdir()
    (done.parent / "qc/flags.json").write_text("x")
    _run("lats_make_lists.sh", "-b", bids, "-o", "d0", "--skip-done", env=env, cwd=tmp_path)
    assert [r[0] for r in _rows(tmp_path / "d0/longitudinal.tsv")] == ["sub-01", "sub-06"], "a run from an older LATS is listed, to be laid out"
    done.write_text("x")
    _run("lats_make_lists.sh", "-b", bids, "-o", "d", "--skip-done", env=env, cwd=tmp_path)
    assert [r[0] for r in _rows(tmp_path / "d/longitudinal.tsv")] == ["sub-06"]

    r = _run("lats_make_lists.sh", "-b", bids, "--cross", "some", env=env, cwd=tmp_path, ok=False)
    assert r.returncode == 2 and "--cross must be" in r.stderr


def test_submit_and_task(bids, env, tmp_path):
    _run("lats_make_lists.sh", "-b", bids, "-o", "lists", env=env, cwd=tmp_path)
    sif = tmp_path / "lats.sif"
    sif.write_text("")
    lst = tmp_path / "lists/longitudinal.tsv"

    r = _run("lats_submit.sh", "-l", lst, "-i", sif, "--dry-run", env=env, cwd=tmp_path)
    assert "--array=1-2%20" in r.stdout and not (tmp_path / "lats_logs").exists()

    r = _run("lats_submit.sh", "-l", lst, "-i", sif, "-p", "cpu", "-c", "4", "-P", "5",
             env=env, cwd=tmp_path)
    assert "submitted array job 4242" in r.stdout
    args = Path(env["STUB_LOG"]).read_text().splitlines()
    for a in ["--array=1-2%5", "--cpus-per-task=4", "--partition=cpu", str(HPC / "lats_task.sh"),
              str(sif), "-M", "T1w", "--prior-refine"]:
        assert a in args
    frozen = Path(args[args.index(str(HPC / "lats_task.sh")) + 1])
    assert frozen.read_text() == lst.read_text()

    r = _run("lats_submit.sh", "-l", lst, "-i", sif, "--", "-M", "T1w", "-j", "2", env=env,
             cwd=tmp_path, ok=False)
    assert "set per run" in r.stderr

    slurm = {"SLURM_ARRAY_TASK_ID": "2", "SLURM_CPUS_PER_TASK": "4", "STUB_MODE": "fail"}
    lats = ["-M", "T1w", "--prior-refine"]
    r = _run("lats_task.sh", frozen, sif, *lats, env=env, cwd=tmp_path, extra_env=slurm, ok=False)
    assert r.returncode == 1 and "FAILED: sub-06" in r.stderr
    assert (Path(_rows(frozen)[1][2]) / "inputs.txt").read_text().splitlines() == _rows(frozen)[1][3:], "LATS names the sessions from inputs.txt"
    Path(_rows(frozen)[1][2], "details/qc").mkdir(parents=True)
    Path(_rows(frozen)[1][2], "details/qc/flags.json").write_text("left by a run that stopped before it was laid out")
    r = _run("lats_task.sh", frozen, sif, *lats, env=env, cwd=tmp_path, extra_env=slurm, ok=False)
    assert "FAILED: sub-06" in r.stderr and "finished and arranged: no" in r.stderr, "only the top-level flags mark a finished run"
    r = _run("lats_task.sh", frozen, sif, *lats, env=env, cwd=tmp_path, extra_env={**slurm, "STUB_FLOCK": "1"}, ok=False)
    assert r.returncode == 1 and "another task is running LATS" in r.stderr and "FAILED" not in r.stderr
    r = _run("lats_task.sh", frozen, sif, *lats, env=env, cwd=tmp_path, extra_env={**slurm, "STUB_FLOCK": "71"}, ok=False)
    assert "running without a lock" in r.stdout and "FAILED: sub-06" in r.stderr

    r = _run("lats_task.sh", frozen, sif, *lats, env=env, cwd=tmp_path,
             extra_env={**slurm, "STUB_MODE": "ok"})
    row = _rows(frozen)[1]
    call = Path(env["STUB_LOG"]).read_text().splitlines()
    binds = call[3].split(",")
    assert call[:3] == ["run", "--cleanenv", "--bind"] and binds[-1] == str(Path(row[2]).parent)
    assert sorted(binds[:-1]) == sorted({f"{Path(x).parent}:{Path(x).parent}:ro" for x in row[3:]})
    assert call[4:] == [str(sif), "-o", row[2], "-c", "MultiProc", "-j", "4", *lats, *row[3:]]
    assert "done:" in r.stdout

    Path(env["STUB_LOG"]).unlink()
    r = _run("lats_task.sh", frozen, sif, *lats, env=env, cwd=tmp_path, extra_env=slurm)
    assert "already done" in r.stdout and not Path(env["STUB_LOG"]).exists()


def test_qa_mode_lists_submits_and_reapplies(bids, env, tmp_path):
    qa = bids / "derivatives" / "lats-qa"
    f = qa / "sub-01" / "anat" / "sub-01_space-sst_desc-qa_dseg.nii.gz"
    side = f.with_name("sub-01_space-sst_desc-qa_dseg.json")
    f.parent.mkdir(parents=True)
    f.write_bytes(b"labels")
    record = lambda status, decision: side.write_text(f'{{\n  "status": "{status}",\n  "decision": "{decision}"\n}}\n')
    _run("lats_make_lists.sh", "-b", bids, "-o", "q0", "--qa", qa, env=env, cwd=tmp_path)
    assert _rows(tmp_path / "q0/longitudinal.tsv") == [], "labels without a record are not re-applied"
    record("in progress", "null")
    _run("lats_make_lists.sh", "-b", bids, "-o", "q0", "--qa", qa, env=env, cwd=tmp_path)
    assert _rows(tmp_path / "q0/longitudinal.tsv") == [], "an unfinished record is not re-applied"
    record("done", "include")
    _run("lats_make_lists.sh", "-b", bids, "-o", "q", "--qa", qa, env=env, cwd=tmp_path)
    assert [r[0] for r in _rows(tmp_path / "q/longitudinal.tsv")] == ["sub-01"]
    assert _rows(tmp_path / "q/cross-sectional.tsv") == []
    assert "runs without included QA labels left out: 2" in (tmp_path / "q/summary.txt").read_text()

    sif = tmp_path / "lats.sif"
    sif.write_text("")
    _run("lats_submit.sh", "-l", tmp_path / "q/longitudinal.tsv", "-i", sif, "--qa", qa, env=env, cwd=tmp_path)
    args = Path(env["STUB_LOG"]).read_text().splitlines()
    assert f"--export=ALL,LATS_QA_DIR={qa.resolve()}" in args
    frozen = Path(args[args.index(str(HPC / "lats_task.sh")) + 1])

    out = Path(_rows(frozen)[0][2])
    (out / "stats").mkdir(parents=True)
    (out / "stats/volumes.csv").write_text("from the first run")
    slurm = {"SLURM_ARRAY_TASK_ID": "1", "SLURM_CPUS_PER_TASK": "1", "STUB_MODE": "ok", "LATS_QA_DIR": str(qa.resolve())}
    task = lambda **kw: _run("lats_task.sh", frozen, sif, "-M", "T1w", env=env, cwd=tmp_path, extra_env={**slurm, **kw}, ok=False)
    r = task()
    call = Path(env["STUB_LOG"]).read_text().splitlines()
    assert r.returncode == 0 and "done:" in r.stdout
    assert call[call.index("--qa-labels") + 1] == str(f.resolve())
    assert f"{f.parent.resolve()}:{f.parent.resolve()}:ro" in call[3].split(",")

    Path(env["STUB_LOG"]).unlink()
    r = task()
    assert "already applied" in r.stdout and not Path(env["STUB_LOG"]).exists()
    _run("lats_make_lists.sh", "-b", bids, "-o", "q2", "--qa", qa, "--skip-done", env=env, cwd=tmp_path)
    assert _rows(tmp_path / "q2/longitudinal.tsv") == []

    side.write_text(side.read_text() + "\n")
    Path(env["STUB_LOG"]).unlink(missing_ok=True)
    r = task()
    assert "already applied" not in r.stdout and Path(env["STUB_LOG"]).exists(), "a changed record (e.g. the midline) is re-applied"
    record("done", "exclude")
    r = task()
    assert "no included QA labels" in r.stdout
    record("done", "include")
    f.write_bytes(b"labels, touched up again")
    r = task(STUB_MODE="fail")
    assert r.returncode == 1 and "QA labels applied: no" in r.stderr
    r = task()
    assert r.returncode == 0 and Path(env["STUB_LOG"]).exists()
    side.unlink()
    assert "no included QA labels" in task().stdout

    (out / "details/qa_applied.json").unlink()
    Path(env["STUB_LOG"]).unlink()
    side.write_text('{\n  "status": "done",\n  "decision": "include",\n  "unchanged": true\n}\n')
    assert "already applied" in task().stdout and not Path(env["STUB_LOG"]).exists(), "a template included as LATS left it"
    _run("lats_make_lists.sh", "-b", bids, "-o", "q3", "--qa", qa, "--skip-done", env=env, cwd=tmp_path)
    assert _rows(tmp_path / "q3/longitudinal.tsv") == []


def test_task_binds_symlink_targets(env, tmp_path):
    raw = tmp_path / "raw"
    for i in (1, 2):
        _touch(raw / f"visit{i}" / "T1.nii.gz")
        (raw / f"visit{i}" / "T1w.nii.gz").symlink_to("T1.nii.gz")
        (tmp_path / f"store{i}").symlink_to(raw / f"visit{i}")
        link = tmp_path / f"bids/sub-01/ses-0{i}/anat/sub-01_ses-0{i}_T1w.nii.gz"
        link.parent.mkdir(parents=True)
        link.symlink_to(Path("../../../..") / f"store{i}" / "T1w.nii.gz")
    _run("lats_make_lists.sh", "-b", tmp_path / "bids", "-o", "lists", env=env, cwd=tmp_path)
    sif = tmp_path / "lats.sif"
    sif.write_text("")
    _run("lats_task.sh", "lists/longitudinal.tsv", sif, "-M", "T1w", env=env, cwd=tmp_path,
         extra_env={"SLURM_ARRAY_TASK_ID": "1", "STUB_MODE": "ok"})
    binds = Path(env["STUB_LOG"]).read_text().splitlines()[3].split(",")
    args = Path(env["STUB_LOG"]).read_text().splitlines()
    for i in (1, 2):
        d = (raw / f"visit{i}").resolve()
        assert f"{d}:{d}:ro" in binds and str(d / "T1.nii.gz") in args
    assert not any("bids/sub-01" in a for a in args)


def test_task_checks_sessions(bids, env, tmp_path):
    _run("lats_make_lists.sh", "-b", bids, "-o", "lists", env=env, cwd=tmp_path)
    sif = tmp_path / "lats.sif"
    sif.write_text("")

    def task(*a, ok=True):
        return _run("lats_task.sh", "lists/longitudinal.tsv", sif, "-M", "T1w", *a, env=env, cwd=tmp_path,
                    extra_env={"SLURM_ARRAY_TASK_ID": "1", "STUB_MODE": "ok"}, ok=ok)

    task()
    row = _rows(tmp_path / "lists/longitudinal.tsv")[0]
    out = Path(row[2])
    assert (out / "inputs.txt").read_text().splitlines() == row[3:]
    assert "already done, skipping" in task().stdout
    (out / "inputs.txt").unlink()
    r = task()
    assert "no inputs.txt" in r.stdout and "already done, skipping" in r.stdout
    _touch(bids / "sub-01/ses-03/anat/sub-01_ses-03_T1w.nii.gz")
    (out / "inputs.txt").write_text("\n".join(row[3:]) + "\n")
    r = _run("lats_make_lists.sh", "-b", bids, "-o", "lists", "--skip-done", env=env, cwd=tmp_path)
    assert "sessions changed" in r.stderr
    assert len(_rows(tmp_path / "lists/longitudinal.tsv")[0]) == 6
    r = task(ok=False)
    assert r.returncode == 1 and "sessions changed: resubmit just this line (--tasks) with --overwrite" in r.stderr
    (out / "details/pre_qa").mkdir()
    r = task(ok=False)
    assert r.returncode == 1 and "through QA" in r.stderr and "--overwrite" not in r.stderr
    before = (out / "inputs.txt").read_text()
    r = _run("lats_task.sh", "lists/longitudinal.tsv", sif, "-M", "T1w", "--overwrite", env=env, cwd=tmp_path,
             extra_env={"SLURM_ARRAY_TASK_ID": "1", "STUB_MODE": "refuse"}, ok=False)
    assert r.returncode == 1 and (out / "inputs.txt").read_text() == before, "a refused rerun keeps the finished run's sessions"
    r = _run("lats_make_lists.sh", "-b", bids, "-o", "lists", "--skip-done", env=env, cwd=tmp_path)
    assert "through QA" in r.stderr and "--overwrite" not in r.stderr
    (out / "details/pre_qa").rmdir()
    task("--overwrite")
    assert len((out / "inputs.txt").read_text().splitlines()) == 3


def test_task_lays_out_a_run_from_an_older_lats(bids, env, tmp_path):
    _run("lats_make_lists.sh", "-b", bids, "-o", "lists", env=env, cwd=tmp_path)
    sif = tmp_path / "lats.sif"
    sif.write_text("")
    row = _rows(tmp_path / "lists/longitudinal.tsv")[0]
    out = Path(row[2])
    (out / "qc").mkdir(parents=True)
    (out / "qc/flags.json").write_text("{}")
    (out / "inputs.txt").write_text("\n".join(row[3:-1]) + "\n")
    task = lambda: _run("lats_task.sh", "lists/longitudinal.tsv", sif, "-M", "T1w", env=env, cwd=tmp_path,
                        extra_env={"SLURM_ARRAY_TASK_ID": "1", "STUB_MODE": "ok"}, ok=False)
    r = task()
    assert r.returncode == 1 and "sessions changed" in r.stderr and not Path(env["STUB_LOG"]).exists()
    (out / "inputs.txt").write_text("\n".join(row[3:]) + "\n")
    r = task()
    assert r.returncode == 0 and Path(env["STUB_LOG"]).exists(), "the container lays out the finished run"
