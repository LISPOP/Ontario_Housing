"""Parse Markham's monthly building permit statistics (PDF) into one CSV.

Source: https://www.markham.ca/economic-development-business/building-permits/building-statistics
The 2021 and 2022 monthly reports are saved as Data/Building_permit_data/Markham/YYYYMM.pdf.

Requires pdfplumber (pip install pdfplumber). Run from the project folder:
  python R_Scripts/2.1_parse_markham_permits.py Data/Building_permit_data/Markham Data/Building_permit_data/Markham/markham_permits_2021_2022.csv

Each report follows Statistics Canada's building permit survey layout:
  Section A  Major construction projects, one row per permit ("folder")
  Section B  Minor residential additions and renovations under $50,000 (totals only)
  Section C  Minor non-residential projects under $250,000 (totals only)
  Section D  Residential demolitions (counts only)
Only Section A lists permits, so only it is parsed. Permits in Sections B and C are not
in the CSV. Reports give the month a permit was issued, not the day.

Two layouts are used:
  to April 2022   landscape pages; owner and builder columns; each cell starts on the
                  permit's line and wraps downward; units created and lost as "1 / 0"
  from May 2022   narrower pages; builder column only; each cell is centred on the
                  permit's line, so it can start above it
Fields inside a cell run together without separators in the first layout
("28 Abercorn RdMarkham ON L3P 1V4PLAN 4949 LOT 57"), so the location is split with
patterns for the community, "ON" and the postal code.

Every page of Section A ends with "Total For This Page" (value, units created and lost,
area). The script checks the permits it read against those totals and prints any page
that does not match.
"""
import csv
import re
import sys
from datetime import datetime
from pathlib import Path

import pdfplumber

FOLDER = r"\d{2} \d{6,7} [0-9A-Z]{3} [0-9A-Z]{2}"
LAYOUTS = {
    # field: (x0 from, x0 to)
    "landscape": {
        "line": (20, 55), "permit_number": (55, 170), "owner": (170, 360), "builder": (360, 540),
        "location": (540, 728), "building_type": (728, 848), "work_type": (848, 965),
        "value": (965, 1020), "units_created": (1020, 1069), "units_lost": (1075, 1120),
        "area": (1120, 1175), "line_check": (1175, 1300),
    },
    "portrait": {
        "permit_number": (125, 230), "builder": (265, 430), "location": (430, 546),
        "building_type": (546, 650), "work_type": (650, 740), "value": (740, 800),
        "units_created": (800, 836), "units_lost": (840, 875), "area": (875, 930),
        "line_check": (930, 1000),
    },
}
COLUMNS = [
    "report_month", "line", "permit_number", "building_type", "work_type",
    "estimated_value_thousands", "units_created", "units_lost", "area_m2",
    "project_address", "project_community", "project_postal_code", "legal_description",
    "location_raw", "owner_raw", "builder_raw", "report_layout", "source_file", "source_page",
]
COMMUNITIES = ["Markham", "Thornhill", "Unionville", "Stouffville", "Richmond Hill", "Toronto", "Scarborough",
               "Vaughan", "Concord", "Woodbridge", "Pickering", "Uxbridge", "Cornell", "Milliken", "Buttonville",
               "Box Grove", "Cedar Grove", "Locust Hill", "Victoria Square", "Gormley"]
LOCATION_RE = re.compile(
    # "ON" can run straight into the legal description ("Markham ONPLAN 65M3103")
    r"^(?P<street>.*?)\s*(?P<community>" + "|".join(sorted(COMMUNITIES, key=len, reverse=True)) + r")\s*,?\s+(?:Ontario|ON)\s*"
    r"(?P<postal>[A-Z]\d[A-Z]\s?\d[A-Z]\d)?\s*(?P<legal>.*)$", re.I)


def squish(s):
    return re.sub(r"\s+", " ", s or "").strip()


def number(s):
    s = squish(s).replace(",", "")
    return s if re.fullmatch(r"-?\d+(\.\d+)?", s) else ("" if not s else s)


def split_location(raw):
    m = LOCATION_RE.match(squish(raw))
    if not m:
        return "", "", "", ""
    postal = m.group("postal") or ""
    if postal:
        postal = re.sub(r"\s", "", postal).upper()
        postal = postal[:3] + " " + postal[3:]
    return squish(m.group("street")), m.group("community").title(), postal, squish(m.group("legal"))


def section_a_page(text):
    return "Folder No." in text and not re.search(r"Minor Residential|Minor Non-Residential|Residential Demolitions", text)


def parse_report(path):
    month = datetime.strptime(path.stem[:6], "%Y%m").strftime("%Y-%m")
    records, checks = [], []
    last_rec = None
    with pdfplumber.open(path) as pdf:
        for pn, page in enumerate(pdf.pages, start=1):
            text = page.extract_text() or ""
            if not section_a_page(text):
                continue
            layout = "landscape" if page.width > 1150 else "portrait"
            cols = LAYOUTS[layout]
            words = page.extract_words(keep_blank_chars=True, x_tolerance=1.5, y_tolerance=2)
            # The column headings end above the first permit
            header_bottom = max((w["bottom"] for w in words if w["text"].strip().startswith(("Line", "(1)", "Created/Lost", " Created/Lost"))), default=100)
            words = [w for w in words if w["top"] > header_bottom + 1 and w["text"].strip()]
            # "Total For This Page" and "Total For Section A" rows: kept for the check, not as permits
            total_tops = [w["top"] for w in words if w["text"].strip().startswith("Total For")]
            totals = {}
            for t in total_tops:
                kind = next(w["text"].strip() for w in words if w["top"] == t and w["text"].strip().startswith("Total For"))
                row = [w for w in words if abs(w["top"] - t) < 2 and not w["text"].strip().startswith("Total For")]
                totals[kind.rstrip(":")] = {f: number(" ".join(w["text"] for w in row if lo <= w["x0"] < hi))
                                            for f, (lo, hi) in cols.items() if f in ("value", "units_created", "units_lost", "area")}
            words = [w for w in words if not any(abs(w["top"] - t) < 2 for t in total_tops)]
            # Permit anchors
            anchors = []
            for w in words:
                t = w["text"].strip()
                lo, hi = cols["permit_number"]
                if not (lo <= w["x0"] < hi or (layout == "portrait" and 100 <= w["x0"] < hi)):
                    continue
                m = re.fullmatch(r"(?:(\d+)\s+)?(" + FOLDER + r")", t)
                if m:
                    anchors.append({"top": w["top"], "line": m.group(1), "permit_number": m.group(2)})
            anchors.sort(key=lambda a: a["top"])
            page_recs = []
            for a in anchors:
                rec = {c: "" for c in COLUMNS}
                rec.update(report_month=month, permit_number=a["permit_number"], line=a["line"] or "",
                           report_layout=layout, source_file=path.name, source_page=pn)
                rec["_cells"] = {f: [] for f in cols}
                rec["_top"] = a["top"]
                page_recs.append(rec)
            for w in sorted(words, key=lambda w: (w["top"], w["x0"])):
                t = w["text"].strip()
                if any(abs(w["top"] - a["top"]) < 0.5 and re.fullmatch(r"(?:\d+\s+)?" + FOLDER, t) for a in anchors):
                    continue
                if layout == "landscape":
                    # Cells start on the permit's line and wrap downward
                    owners = [r for r in page_recs if r["_top"] <= w["top"] + 1.0]
                    rec = owners[-1] if owners else last_rec
                else:
                    # Cells are centred on the permit's line
                    rec = min(page_recs, key=lambda r: abs(r["_top"] - w["top"])) if page_recs else None
                if rec is None:
                    continue
                for f, (lo, hi) in cols.items():
                    if lo <= w["x0"] < hi:
                        if t != "/":
                            rec["_cells"][f].append(w["text"])
                        break
            for rec in page_recs:
                cells = {f: squish(" ".join(v)) for f, v in rec.pop("_cells").items()}
                rec.pop("_top")
                rec["line"] = rec["line"] or cells.get("line", "")
                rec.update(building_type=cells["building_type"], work_type=cells["work_type"],
                           estimated_value_thousands=number(cells["value"]),
                           units_created=number(cells["units_created"]), units_lost=number(cells["units_lost"]),
                           area_m2=number(cells["area"]), location_raw=cells["location"],
                           owner_raw=cells.get("owner", ""), builder_raw=cells["builder"])
                rec["_line_check"] = cells["line_check"]
                (rec["project_address"], rec["project_community"], rec["project_postal_code"],
                 rec["legal_description"]) = split_location(cells["location"])
                for f in ("units_created", "units_lost"):
                    if re.fullmatch(r"-?\d+\.0", rec[f]):
                        rec[f] = rec[f][:-2]
            records.extend(page_recs)
            if page_recs:
                last_rec = page_recs[-1]
            # Check the permits on this page against the page total. On the last page
            # of the later layout, "Total For This Page" is a running total for the
            # whole section, so a match on either counts.
            if "Total For This Page" in totals:
                tot = totals["Total For This Page"]
                def sums(recs):
                    return {"value": sum(float(r["estimated_value_thousands"] or 0) for r in recs),
                            "units_created": sum(float(r["units_created"] or 0) for r in recs),
                            "units_lost": sum(float(r["units_lost"] or 0) for r in recs),
                            "area": sum(float(r["area_m2"] or 0) for r in recs)}
                page_sum, running_sum = sums(page_recs), sums(records)
                bad = {f: (page_sum[f], tot[f]) for f in page_sum
                       if tot.get(f) not in ("", None)
                       and abs(page_sum[f] - float(tot[f])) > 0.5 and abs(running_sum[f] - float(tot[f])) > 0.5}
                checks.append((pn, len(page_recs), bad))
    return records, checks


def main(folder, out):
    all_records, problems = [], 0
    for path in sorted(Path(folder).glob("20[0-9][0-9][01][0-9].pdf")):
        records, checks = parse_report(path)
        lines = [int(r["line"]) for r in records if r["line"].isdigit()]
        line_gaps = sorted(set(range(1, max(lines) + 1)) - set(lines)) if lines else []
        mismatched = [r["permit_number"] for r in records if r.pop("_line_check") not in ("", r["line"])]
        bad_pages = [(pn, bad) for pn, n, bad in checks if bad]
        print(f"{path.name}: {len(records)} permits, lines 1-{max(lines) if lines else 0}, "
              f"missing line numbers {line_gaps[:10]}, pages not matching their totals {bad_pages}, "
              f"line number mismatches {mismatched[:5]}")
        problems += bool(line_gaps or bad_pages or mismatched)
        all_records.extend(records)
    with open(out, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=COLUMNS)
        w.writeheader()
        w.writerows(all_records)
    print(f"Wrote {len(all_records)} permits to {out}; reports with problems: {problems}")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
