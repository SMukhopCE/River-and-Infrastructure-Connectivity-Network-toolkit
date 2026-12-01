"""
poll_streamstats_batches.py -- wait for StreamStats Batch Processor batches to finish and download their results.

Usage (from validation/fetch/):
    python3 poll_streamstats_batches.py EMAIL BATCH_ID [BATCH_ID ...] [--every SECONDS] [--max-hours H]

Every --every seconds (default 1800) it asks the Batch Processor for the batches submitted under EMAIL
(https://streamstats.usgs.gov/batchprocessor/batch/?emailAddress=..., the call the "Batch Status" tab makes) and, for
each listed batch that is complete (StatusID 3 "Complete: Successful" or 7 "Complete: Partially Successful"),
downloads ResultsURL (with ".zip" added if missing) to streamstats_batch/<GeometryFilename without .zip><ID>.zip, the name
v1g_streamstats_batch_results.py expects. A file that already exists is not overwritten. A batch that ends in an error
status (4, 5, 6) or is deleted (8) is reported and not waited for. It stops when every listed batch is done or failed,
or after --max-hours (default 72). Status codes: https://streamstats.usgs.gov/batchprocessor/status/.
The email address is passed on the command line so it isn't stored in the repository.
"""
import json, os, sys, time, urllib.request, urllib.parse, zipfile
from datetime import datetime

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "scripts"))
from common import VAL                                         # $RICON_DATA/validation
SSB = os.path.join(VAL, "streamstats_batch")
API = "https://streamstats.usgs.gov/batchprocessor/batch/?"
DONE, FAILED = {"3", "7"}, {"4", "5", "6", "8"}


def log(msg):
    print(f"{datetime.now():%Y-%m-%d %H:%M} {msg}", flush=True)


def status(email):
    with urllib.request.urlopen(API + urllib.parse.urlencode({"emailAddress": email}), timeout=120) as r:
        return {str(b["ID"]): b for b in json.loads(r.read())}


def download(b):
    out = os.path.join(SSB, f"{os.path.splitext(b['GeometryFilename'])[0]}{b['ID']}.zip")
    if os.path.exists(out):
        log(f"{b['ID']}: {os.path.basename(out)} already there, not downloaded again")
        return out
    tmp = out + ".part"
    url = b["ResultsURL"] if b["ResultsURL"].endswith(".zip") else b["ResultsURL"] + ".zip"   # the API gives it with .zip
    urllib.request.urlretrieve(url, tmp)
    with zipfile.ZipFile(tmp) as z:
        bad = z.testzip()
        gdb = [n for n in z.namelist() if ".gdb/" in n]
    if bad or not gdb:
        os.remove(tmp)
        raise RuntimeError(f"{b['ID']}: downloaded zip is damaged or has no .gdb ({bad})")
    os.rename(tmp, out)
    log(f"{b['ID']}: downloaded {os.path.basename(out)} ({os.path.getsize(out):,} bytes)")
    return out


if __name__ == "__main__":
    args = sys.argv[1:]
    every = int(args[args.index("--every") + 1]) if "--every" in args else 1800
    max_h = float(args[args.index("--max-hours") + 1]) if "--max-hours" in args else 72
    pos = [a for i, a in enumerate(args) if not a.startswith("--") and (i == 0 or args[i - 1] not in ("--every", "--max-hours"))]
    email, ids = pos[0], pos[1:]
    todo, t0 = set(ids), time.time()
    while todo:
        try:
            st = status(email)
        except Exception as e:
            log(f"status request failed: {type(e).__name__} {e}")
            st = {}
        for i in sorted(todo):
            b = st.get(i)
            if b is None:
                if st:
                    log(f"{i}: not in the list for this address")
                continue
            sid = str(b["StatusID"])
            if sid in DONE:
                try:
                    download(b)
                    log(f"{i}: {b['GeometryFilename']} status {sid}; points ok {b['NumberPointsSuccessful']}, "
                        f"partial {b['NumberPointsPartiallySuccessful']}, failed {b['NumberPointsFailed']}")
                    todo.discard(i)
                except Exception as e:
                    log(f"{i}: download failed, will retry: {type(e).__name__} {e}")
            elif sid in FAILED:
                log(f"{i}: {b['GeometryFilename']} ended with status {sid}; not downloaded")
                todo.discard(i)
            else:
                log(f"{i}: {b['GeometryFilename']} status {sid} (started {b['TimeStarted']})")
        if not todo:
            break
        if time.time() - t0 > max_h * 3600:
            log(f"stopping after {max_h} h; still waiting for {sorted(todo)}")
            sys.exit(2)
        time.sleep(every)
    log("all listed batches finished")
