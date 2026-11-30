"""Verify a HydroShare BagIt download against manifest-md5.txt and tagmanifest-md5.txt.

Usage: python3 -I verify_bag.py <bag_dir> [out_csv]

Plain hashes are MD5. Hashes ending in "-N" are S3 multipart ETags: MD5 of the
concatenated per-part MD5 digests, then "-N". The part size is found by trying
common sizes (the one giving N parts that matches).
"""
import csv, hashlib, os, sys

PART_SIZES_MIB = [8, 5, 16, 15, 32, 64, 100, 128]

def md5_file(path, chunk=1 << 20):
    h = hashlib.md5()
    with open(path, "rb") as f:
        for b in iter(lambda: f.read(chunk), b""):
            h.update(b)
    return h.hexdigest()

def etag(path, part):
    digests = []
    with open(path, "rb") as f:
        for b in iter(lambda: f.read(part), b""):
            digests.append(hashlib.md5(b).digest())
    return hashlib.md5(b"".join(digests)).hexdigest() + f"-{len(digests)}"

def check(bag, rel, expected):
    path = os.path.join(bag, rel)
    if not os.path.isfile(path):
        return "missing", ""
    if "-" not in expected:
        got = md5_file(path)
        return ("ok" if got == expected else "bad"), "md5"
    n = int(expected.split("-")[1])
    size = os.path.getsize(path)
    for mib in PART_SIZES_MIB:
        part = mib * 1024 * 1024
        if -(-size // part) != n:
            continue
        if etag(path, part) == expected:
            return "ok", f"etag_{mib}MiB"
    return "bad", "etag"

def main():
    bag = sys.argv[1]
    out = sys.argv[2] if len(sys.argv) > 2 else None
    rows = []
    for mf in ("manifest-md5.txt", "tagmanifest-md5.txt"):
        with open(os.path.join(bag, mf)) as f:
            for line in f:
                if not line.strip():
                    continue
                expected, rel = line.split(None, 1)
                rel = rel.strip()
                status, method = check(bag, rel, expected)
                rows.append(dict(manifest=mf, path=rel, expected=expected,
                                 status=status, method=method))
    listed = {r["path"] for r in rows if r["manifest"] == "manifest-md5.txt"}
    extra = []
    for root, _, files in os.walk(os.path.join(bag, "data")):
        for fn in files:
            rel = os.path.relpath(os.path.join(root, fn), bag)
            if rel not in listed and fn != ".DS_Store":
                extra.append(rel)
    for mf in ("manifest-md5.txt", "tagmanifest-md5.txt"):
        sub = [r for r in rows if r["manifest"] == mf]
        c = {s: sum(r["status"] == s for r in sub) for s in ("ok", "bad", "missing")}
        print(f"{mf}: {len(sub)} listed, ok {c['ok']}, bad {c['bad']}, missing {c['missing']}")
    print(f"multipart ETags checked: {sum(r['method'].startswith('etag') for r in rows)}")
    print(f"files under data/ not in manifest (excl. .DS_Store): {len(extra)}")
    for e in extra:
        print("  extra:", e)
    for r in rows:
        if r["status"] != "ok":
            print("  ", r["status"], r["path"], r["method"])
    if out:
        with open(out, "w", newline="") as f:
            w = csv.DictWriter(f, fieldnames=list(rows[0]))
            w.writeheader(); w.writerows(rows)

if __name__ == "__main__":
    main()
