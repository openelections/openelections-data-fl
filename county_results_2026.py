"""Convert 2026 general-election county precinct files (Clarity-style "CandidateResultsbyPrecinctandParty" CSVs)
into OpenElections files: <out>/20261103__fl__general__<county>__precinct.csv

Output columns: county,precinct,office,district,party,candidate,votes  (same layout as 2022/counties).

Usage: python county_results_2026.py <source dir> [--out 2026/counties]
"""
import argparse, collections, csv, glob, os, re, sys

DATE = "20261103"
PARTIES = {"REP", "DEM", "NPA", "LPF", "NON", "NOP", "WRI", "FFP", "ASP", "IND", "CPF", "MGT", "JEF", "ECO"}

# canonical Governor tickets, keyed by a surname that appears in every spelling of the ticket
GOV = {"Donalds": "Donalds / Avila", "Jolly": "Jolly / Graham", "Burkett": "Burkett / Coto",
       "Abrams": "Abrams / Van Vactor", "Russo": "Russo / Rodriguez", "Datto": "Datto / Santana",
       "Dimanche": "Dimanche / Rojas", "Molieve": "Dimanche / Rojas", "Jewett": "Jewett / Skelly"}

STATEWIDE = [(r"^Governor\b", "Governor"), (r"^(US|United States|U\.S\.) Senat", "U.S. Senate"),
             (r"^Attorney General", "Attorney General"), (r"^Chief Financial Officer", "Chief Financial Officer"),
             (r"^Commissioner of Agriculture", "Commissioner of Agriculture")]
DISTRICTED = [(r"^(Representative (in )?Congress|Rep in Congress|U\.?S\.? Congress|US Rep)\b", "U.S. House"),
              (r"^State Representative\b", "State House"), (r"^State Senator\b", "State Senate")]


# Contests whose source name carries no district number; districts confirmed by matching the candidates
# against other counties' files (county -> {office: district}).
DISTRICT_OVERRIDES = {"Bradford": {"U.S. House": "3", "State Senate": "6", "State House": "10"},
                      "Jefferson": {"U.S. House": "2"}}


def clean(s):
    return re.sub(r"\s+", " ", s.replace("“", '"').replace("”", '"')).strip()


def office_of(contest):
    c = clean(contest)
    for pat, name in STATEWIDE:
        if re.search(pat, c, re.I):
            return name, ""
    for pat, name in DISTRICTED:
        if re.search(pat, c, re.I):
            m = re.search(r"\b(?:District|Dist)\.?\s*(\d+)", c, re.I)
            return name, (str(int(m.group(1))) if m else "")
    return c, ""


def candidate_of(raw, party, office):
    c = clean(raw)
    low = c.lower()
    if low in ("overvotes", "over votes"): return "Over Votes", ""
    if low in ("undervotes", "under votes"): return "Under Votes", ""
    if low.startswith("write-in") or low.startswith("write in"): return "Write-in", ""
    m = re.match(r"^(\w{3}) (.+)$", c)                       # "REP Ashley Moody"
    if m and m.group(1) in PARTIES:
        party, c = m.group(1), m.group(2)
    m = re.match(r"^(.+?) - (\w{3})$", c)                    # "Ashley Moody - REP"
    if m and m.group(2) in PARTIES:
        c, party = m.group(1), m.group(2)
    if office == "Governor":
        for k, v in GOV.items():
            if k in c:
                return v, party
    return c, party


def convert(src, county, out_dir, problems):
    rows = collections.OrderedDict()
    for r in csv.DictReader(open(src, encoding="utf-8-sig", newline="")):
        office, district = office_of(r["Contest"])
        party = r["Party"].strip()
        cand, party = candidate_of(r["Candidate Issue"], party, office)
        if party in ("STATS", "WRI"): party = ""
        if party in ("NON", "NOP") and cand not in ("Yes", "No") and not re.match(r"(Yes|No|For|Against|Retain|Remove)\b", cand): party = "NPA"
        elif party == "NON": party = "NOP"
        votes = r["Total Votes"].replace(",", "").strip()
        if not votes.isdigit():
            problems.append((county, "bad votes", r)); continue
        if not district:
            district = DISTRICT_OVERRIDES.get(county, {}).get(office, "")
        if office in ("U.S. House", "State House", "State Senate") and not district:
            problems.append((county, "no district", r["Contest"]))
        key = (clean(r["Precinct Name"]), office, district, party, cand)
        rows[key] = rows.get(key, 0) + int(votes)
    name = re.sub(r"[ -]", "_", county.lower()).replace(".", "")
    path = os.path.join(out_dir, f"{DATE}__fl__general__{name}__precinct.csv")
    with open(path, "w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh, lineterminator="\n")
        w.writerow(["county", "precinct", "office", "district", "party", "candidate", "votes"])
        for (pct, office, district, party, cand), v in rows.items():
            w.writerow([county, pct, office, district, party, cand, v])
    return len(rows)


def main():
    ap = argparse.ArgumentParser(); ap.add_argument("src"); ap.add_argument("--out", default="2026/counties")
    a = ap.parse_args(); os.makedirs(a.out, exist_ok=True)
    problems = []
    for f in sorted(glob.glob(os.path.join(a.src, "* FL CandidateResultsbyPrecinctandParty_*.csv"))):
        county = os.path.basename(f).split(" FL ")[0]
        print(county, convert(f, county, a.out, problems))
    seen = set()
    for p in problems:
        if (p[0], p[1], str(p[2])[:60]) not in seen:
            seen.add((p[0], p[1], str(p[2])[:60])); print("PROBLEM", p, file=sys.stderr)
    print(len(problems), "problems", file=sys.stderr)


if __name__ == "__main__":
    main()
