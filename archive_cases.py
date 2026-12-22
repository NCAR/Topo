#!/usr/bin/env python3
"""
Move finished Topo cases to /glade/campaign and leave a symlink behind.

For each case:   rsync -a  ->  verify  ->  rm -rf source  ->  ln -s target source

DRY RUN BY DEFAULT.  Nothing is copied and nothing is deleted unless --commit
is given.  Even with --commit, a case is deleted only after its verification
passes; a failed verification leaves BOTH copies in place and moves on.

Safe to re-run: a case that is already a symlink is skipped, and a case whose
destination already exists is re-verified rather than re-copied.

  ./archive_cases.py --list cases_to_archive.txt              # dry run
  ./archive_cases.py --list cases_to_archive.txt --commit
  ./archive_cases.py --case ne30pg3_..._v310_e05 --commit
"""

import argparse
import os
import shutil
import subprocess
import sys
import time

CASES_DIR = "/glade/work/juliob/Topo/NCARTopoJTB-fire/cases"
DEST_ROOT = "/glade/campaign/work/juliob/TopoFiles/cases"

# Referenced by GW_UnitTest/cases/*/drv_in (bnd_topo). Moving them is fine --
# the symlink keeps the absolute path working -- but they are called out so a
# mistake here is noisy rather than silent.
GW_UNITTEST_DEPS = {
    "ne30pg3_Sco100_Rw025_v202_rch1p0_e01",
    "ne30pg3_Sco100_Rw050_v202_rch1p0_e01",
    "ne30pg3_Sco100_v202_rch1p0_e01",
    "ne30pg3_Sco100_Rw050_It02_Aw50_Wm1_Yn00_Px20_Gs05_Ws10_Cp45_scale_pnt_v311_e01",
}

# A case still being written must never be touched. Two independent checks:
# a quiet-time test on file mtimes, and a check that no topo job is in the
# queue at all. The mtime test alone is not enough -- a run can sit for a long
# while in the remap phase without touching the case directory.
QUIET_MINUTES = 30
TOPO_JOBNAMES = ("topodrv",)


def jobs_running():
    """Names of topo jobs currently queued or running, if qstat is available."""
    try:
        r = subprocess.run(["qstat", "-u", os.environ.get("USER", "")],
                           capture_output=True, text=True, timeout=30)
    except Exception:
        return []            # no qstat here; fall back to the mtime test alone
    if r.returncode != 0:
        return []
    hits = []
    for line in r.stdout.splitlines():
        for jn in TOPO_JOBNAMES:
            if jn in line and line.split()[-2:3] != ["F"]:
                hits.append(line.split()[0])
    return hits


def log(msg):
    print(f"[{time.strftime('%H:%M:%S')}] {msg}", flush=True)


def run(cmd):
    return subprocess.run(cmd, capture_output=True, text=True)


def tree_bytes(path):
    """Size of a directory tree, not following symlinks."""
    total = 0
    for root, dirs, files in os.walk(path, followlinks=False):
        for f in files:
            fp = os.path.join(root, f)
            try:
                if not os.path.islink(fp):
                    total += os.path.getsize(fp)
            except OSError:
                pass
    return total


def newest_mtime(path):
    newest = 0.0
    for root, dirs, files in os.walk(path, followlinks=False):
        for f in files:
            try:
                newest = max(newest, os.path.getmtime(os.path.join(root, f)))
            except OSError:
                pass
    return newest


def verify(src, dst, mode):
    """True if dst is a faithful copy of src."""
    if mode == "diff":
        # Byte-for-byte, and reports files present on only one side.
        r = run(["diff", "-rq", src + "/", dst + "/"])
        if r.returncode == 0:
            return True, "diff -rq clean"
        return False, (r.stdout + r.stderr).strip()[:2000] or f"diff rc={r.returncode}"
    # quick: rsync dry-run, size+mtime only
    r = run(["rsync", "-ain", "--delete", src + "/", dst + "/"])
    out = [l for l in r.stdout.splitlines() if l.strip()
           and not l.startswith("sending") and not l.startswith("total")]
    if r.returncode == 0 and not out:
        return True, "rsync dry-run clean"
    return False, "\n".join(out[:40]) or f"rsync rc={r.returncode}"


def human(n):
    for u in ("B", "K", "M", "G", "T"):
        if abs(n) < 1024:
            return f"{n:.1f}{u}"
        n /= 1024.0
    return f"{n:.1f}P"


def handle(case, args):
    src = os.path.join(CASES_DIR, case)
    dst = os.path.join(DEST_ROOT, case)

    if os.path.islink(src):
        log(f"SKIP  {case}: already a symlink -> {os.readlink(src)}")
        return 0
    if not os.path.isdir(src):
        log(f"SKIP  {case}: not found under {CASES_DIR}")
        return 0

    age_min = (time.time() - newest_mtime(src)) / 60.0
    if age_min < QUIET_MINUTES:
        log(f"REFUSE {case}: modified {age_min:.1f} min ago "
            f"(< {QUIET_MINUTES}); a run may still be writing it")
        return 0

    size = tree_bytes(src)
    note = "  [GW_UnitTest dependency]" if case in GW_UNITTEST_DEPS else ""
    log(f"CASE  {case}  {human(size)}{note}")

    if not args.commit:
        log(f"  would rsync -> {dst}")
        log(f"  would verify ({args.verify}), then rm -rf source and symlink")
        return size

    os.makedirs(os.path.dirname(dst), exist_ok=True)
    t0 = time.time()
    log(f"  rsync -> {dst}")
    r = run(["rsync", "-a", "--no-compress", src + "/", dst + "/"])
    if r.returncode != 0:
        log(f"  FAIL rsync rc={r.returncode}: {r.stderr.strip()[:500]}")
        return 0
    dt = time.time() - t0
    rate = size / dt / 1e6 if dt > 0 else 0
    log(f"  copied in {dt/60:.1f} min ({rate:.0f} MB/s)")

    log(f"  verifying ({args.verify}) ...")
    ok, detail = verify(src, dst, args.verify)
    if not ok:
        log(f"  FAIL verification -- BOTH copies left in place, nothing deleted")
        log(f"  {detail}")
        return 0
    log(f"  verified: {detail}")

    shutil.rmtree(src)
    os.symlink(dst, src)
    if not (os.path.islink(src) and os.path.isdir(src)):
        log(f"  ERROR symlink does not resolve! data is at {dst}")
        return 0
    log(f"  done: freed {human(size)}, symlink resolves")
    return size


def main():
    p = argparse.ArgumentParser(description=__doc__,
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    g = p.add_mutually_exclusive_group(required=True)
    g.add_argument("--list", help="file with one case directory name per line "
                                  "(# comments and blanks ignored)")
    g.add_argument("--case", action="append", help="a single case name; repeatable")
    p.add_argument("--commit", action="store_true",
                   help="actually copy, verify, delete and symlink. Without this "
                        "the script only reports what it would do.")
    p.add_argument("--ignore-running-jobs", action="store_true",
                   help="proceed even if a topo job is in the queue (you are "
                        "asserting none of the listed cases is its output)")
    p.add_argument("--verify", choices=("diff", "quick"), default="diff",
                   help="diff = byte-for-byte (default, slow, trustworthy); "
                        "quick = rsync dry-run on size+mtime")
    args = p.parse_args()

    if args.list:
        with open(args.list) as fh:
            cases = [l.strip() for l in fh
                     if l.strip() and not l.lstrip().startswith("#")]
    else:
        cases = args.case

    busy = jobs_running()
    if busy and args.commit and not args.ignore_running_jobs:
        log(f"REFUSING to run: topo job(s) in the queue: {', '.join(busy)}")
        log("A case being written must not be archived. Wait for the job to "
            "finish, or pass --ignore-running-jobs if you are certain none of "
            "the listed cases is its output.")
        return 1
    if busy:
        log(f"NOTE: topo job(s) in the queue: {', '.join(busy)}")

    log(f"{len(cases)} case(s); {'COMMIT' if args.commit else 'DRY RUN'}; "
        f"verify={args.verify}")
    log(f"source {CASES_DIR}")
    log(f"dest   {DEST_ROOT}")
    before = shutil.disk_usage(CASES_DIR).free
    total = 0
    for c in cases:
        try:
            total += handle(c, args)
        except Exception as e:
            log(f"ERROR {c}: {type(e).__name__}: {e}")
    after = shutil.disk_usage(CASES_DIR).free
    log("-" * 60)
    verb = "freed" if args.commit else "would free"
    log(f"{verb} {human(total)} across {len(cases)} case(s)")
    if args.commit:
        log(f"filesystem free: {human(before)} -> {human(after)}")


if __name__ == "__main__":
    sys.exit(main())
