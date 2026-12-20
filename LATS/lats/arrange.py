"""Lay out a finished LATS run: the key files at the top level under BIDS names, everything else in details/, and the
working files in work.zip, first measuring each session's position and image quality if the run has no
details/stats/sessions.csv yet. Also converts a finished run from an older LATS, which kept everything at the top level."""
from __future__ import annotations

import argparse
import csv
import fcntl
import json
import re
import shutil
import sys
import zipfile
from pathlib import Path

from .metrics import POSITION_LIMITS, final_labels, position_flags, write_session_metrics
from .utils.paths import (OLD_LAYOUT, details_dir, flags_path, intermediate_dir, labels_dir, manifest_path, qc_dir, sst_dir,
                          stats_dir, work_zip)

def old_layout(out: Path) -> bool:
    return (Path(out) / "lats_run.json").is_file()


def convert(out: Path) -> None:
    """Moves an older LATS run's outputs into details/."""
    details_dir(out).mkdir(exist_ok=True)
    for n in OLD_LAYOUT:
        if (out / n).exists():
            shutil.move(str(out / n), str(details_dir(out) / n))


def finished(out: Path) -> bool:
    return flags_path(out).is_file()


def arranged(out: Path) -> bool:
    return any(Path(out).glob("*_flags.json"))


def names(out: Path) -> tuple[str, list[str], str]:
    """(subject, session labels, prefix of the run's files), from inputs.txt or the run's image names."""
    tps = json.loads(manifest_path(out).read_text())["timepoints"]
    given = (out / "inputs.txt").read_text().split() if (out / "inputs.txt").is_file() else []
    files = [Path(g).name for g in (given if len(given) == len(tps) else [t["image"] for t in tps])]
    entity = lambda key, f: (m.group(1) if (m := re.search(rf"(?:^|_)({key}-[A-Za-z0-9]+)", f)) else None)
    subs = {entity("sub", f) for f in files}
    sub = subs.pop() if len(subs) == 1 and None not in subs else out.name
    ses = [entity("ses", f) for f in files]
    if None in ses or len(set(ses)) < len(ses):
        ses = [f"tp{i:02d}" for i in range(len(files))]
    return sub, ses, f"{sub}_{ses[0]}" if len(ses) == 1 and ses[0].startswith("ses-") else sub


def _targets(out: Path):
    """(sessions, prefix, files copied to the top level, tables copied with a session column) as (source, target)."""
    sub, ses, prefix = names(out)
    copies = [(sst_dir(out) / "T_template0.nii.gz", out / f"{prefix}_template.nii.gz"),
              (final_labels(out), out / f"{prefix}_template_labels.nii.gz")]
    for i, s in enumerate(ses):
        copies += [(labels_dir(out) / f"tp{i:02d}.nii.gz", out / f"{sub}_{s}_labels.nii.gz"),
                   (qc_dir(out) / f"tp{i:02d}.png", out / "qc" / f"{sub}_{s}.png")]
    tables = [(stats_dir(out) / "volumes.csv", out / f"{prefix}_volumes.csv"),
              (stats_dir(out) / "sessions.csv", out / f"{prefix}_sessions.csv")]
    if len(ses) > 1:
        tables.append((stats_dir(out) / "longitudinal.csv", out / f"{prefix}_change.csv"))
    return ses, prefix, copies, tables


def clear(out: Path) -> None:
    """Removes the top-level files arrange writes for this run."""
    out = Path(out)
    if not manifest_path(out).is_file():
        return
    _, prefix, copies, tables = _targets(out)
    for _, dst in copies + tables + [(None, out / f"{prefix}_flags.json")]:
        dst.unlink(missing_ok=True)
    if (out / "qc").is_dir() and not any((out / "qc").iterdir()):
        (out / "qc").rmdir()


def pack(out: Path) -> None:
    """Zips details/intermediate into work.zip, leaving out the cropped tongues, and checks the zip before deleting."""
    src = intermediate_dir(out)
    files = [p for p in sorted(src.rglob("*")) if p.is_file() and not p.name.endswith("_cropEnhanced.nii.gz")]
    if not files:
        return
    if work_zip(out).exists():
        with zipfile.ZipFile(work_zip(out)) as z:
            whole = z.testzip() is None and {p.relative_to(details_dir(out)).as_posix() for p in files} <= set(z.namelist())
        if not whole:
            raise RuntimeError(f"{out} has both work.zip and unzipped working files in {src}; remove one of them")
    else:
        part = work_zip(out).with_suffix(".zip.part")
        with zipfile.ZipFile(part, "w", zipfile.ZIP_STORED, allowZip64=True) as z:
            for p in files:
                z.write(p, p.relative_to(details_dir(out)))
        with zipfile.ZipFile(part) as z:
            if z.testzip() is not None or len(z.namelist()) != len(files):
                raise RuntimeError(f"{part} failed its check; the working files are kept")
        part.replace(work_zip(out))
    for p in src.rglob("*"):
        if p.is_file() and not p.name.endswith("_cropEnhanced.nii.gz"):
            p.unlink()
    for d in sorted(src.rglob("*"), reverse=True) + [src]:
        if d.is_dir() and not any(d.iterdir()):
            d.rmdir()


def unpack(out: Path) -> None:
    """Puts work.zip back into details/ for a re-apply."""
    z = work_zip(out)
    if not z.is_file():
        return
    with zipfile.ZipFile(z) as f:
        if f.testzip() is not None:
            raise RuntimeError(f"{z} is damaged")
        f.extractall(details_dir(out))
    z.unlink()


def _replace_text(path: Path, text: str) -> None:
    tmp = path.with_name(path.name + ".tmp")
    tmp.write_text(text)
    tmp.replace(path)


def _with_session(src: Path, dst: Path, ses: list[str]) -> None:
    rows = list(csv.DictReader(open(src))) if src.is_file() else []
    if not rows:
        return
    fields = list(rows[0])
    fields.insert(1, "session")
    for r in rows:
        r["session"] = ses[int(r["timepoint"])]
    with open(dst, "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=fields)
        w.writeheader()
        w.writerows(rows)


def arrange(out: Path, zip_work: bool = True) -> None:
    out = Path(out)
    if old_layout(out):
        if not ((out / "qc" / "flags.json").is_file() or (out / "pre_qa").is_dir()):
            raise ValueError(f"{out} holds an unfinished run from an older LATS")
        convert(out)
    if not finished(out):
        raise ValueError(f"{out} holds no finished LATS run")
    if not (stats_dir(out) / "sessions.csv").is_file():
        write_session_metrics(out)
    clear(out)
    ses, prefix, copies, tables = _targets(out)
    for src, dst in copies:
        if src.is_file():
            dst.parent.mkdir(exist_ok=True)
            shutil.copyfile(src, dst)
    for src, dst in tables:
        _with_session(src, dst, ses)
    if zip_work:
        pack(out)
    flags = json.loads(flags_path(out).read_text())
    rows = list(csv.DictReader(open(stats_dir(out) / "sessions.csv")))
    flags["flags"] = [f for f in flags.get("flags", []) if not f.startswith("position_")] + position_flags(rows)
    flags["limits"] = {**flags.get("limits", {}), **POSITION_LIMITS}
    _replace_text(flags_path(out), json.dumps(flags, indent=2) + "\n")
    flags["session_names"] = {f"tp{i:02d}": s for i, s in enumerate(ses)}
    _replace_text(out / f"{prefix}_flags.json", json.dumps(flags, indent=2) + "\n")


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(prog="python -m lats.arrange", description=__doc__)
    p.add_argument("runs", nargs="+", type=Path, help="LATS output folders")
    done = failed = 0
    for out in p.parse_args(argv).runs:
        lock = out / ".lats.lock"
        fd = open(lock, "a") if lock.is_file() else None
        try:
            if fd:
                fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
            arrange(out)
            done += 1
        except BlockingIOError:
            print(f"skipped {out}: a LATS task is running in it", file=sys.stderr)
            failed += 1
        except Exception as exc:
            print(f"skipped {out}: {type(exc).__name__}: {exc}", file=sys.stderr)
            failed += 1
        finally:
            if fd:
                fd.close()
    print(f"arranged {done} run(s), skipped {failed}")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
