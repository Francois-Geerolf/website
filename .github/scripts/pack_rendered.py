"""pack_rendered.py <epoch du checkout> <archive.tar.gz> <motifs exclus...>

Archive les fichiers modifiés depuis le checkout (= tout ce que le job a rendu),
sauf ceux que deploy.sh n'envoie pas. Les fichiers suivis viennent du checkout de
l'autre runner.
"""
import fnmatch, os, sys, tarfile

since, out, excl = int(sys.argv[1]) + 5, sys.argv[2], sys.argv[3:]
skip = lambda n: any(fnmatch.fnmatch(n, e) for e in excl)
n = 0
with tarfile.open(out, "w:gz", compresslevel=3) as tar:
    for root, dirs, files in os.walk("."):
        dirs[:] = [d for d in dirs if not skip(d)]
        for f in files:
            p = os.path.join(root, f)
            if (f == "robots.txt" and root == "." or not skip(f)) and os.lstat(p).st_mtime >= since:
                tar.add(p); n += 1
print(f"{n} fichiers, {os.path.getsize(out) / 1e6:.0f} Mo")
sys.exit(0 if n else 1)
