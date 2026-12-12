import csv
import re
import sys

with open(sys.argv[1]) as source:
    visits = {r["id"]: r["visit"] for r in csv.DictReader(source)}
pattern = re.compile(r'"(E10|E11|O24)([0-9]*)":(\d{4}-\d{2}-\d{2})')
seen = set()
with open("/Users/apple/Desktop/ukbb数据/ICD10_41270_41280/f.41270_41280") as records, open(sys.argv[2], "w") as result:
    writer = csv.writer(result)
    writer.writerow(["id", "e11", "other"])
    next(records)
    for row in records:
        pid, codes = row.split("\t", 1)
        if pid not in visits:
            continue
        assert pid not in seen
        seen.add(pid)
        diagnoses = [(code, suffix) for code, suffix, date in pattern.findall(codes)
                     if date <= visits[pid]]
        writer.writerow([pid, int(any(c == "E11" for c, s in diagnoses)),
                         int(any(c == "E10" or (c == "O24" and s.startswith("4"))
                                 for c, s in diagnoses))])
