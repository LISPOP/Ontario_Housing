"""Parse Burlington's monthly Issuance Listing reports (PDF) into one CSV.

The 2021 and 2022 monthly reports (JAN2021.pdf to DEC2022.pdf) sit in
Data/Building_permit_data/Burlington/2021 Issuance Listing Reports and
Data/Building_permit_data/Burlington/2022 Issuance Listing Reports.

Requires pdfplumber (pip install pdfplumber). Run from the project folder:
  python R_Scripts/2.1_parse_burlington_permits.py Data/Building_permit_data/Burlington Data/Building_permit_data/Burlington/burlington_permits_2021_2022.csv

It prints, for each report, the number of permits read and checks the report's own
"Total" line (units, GFA and construction value) against the sums of the rows read.

Each permit in a report is a fixed block:
  values          FILE NUMBER | DATE ISSUED | BUILDING TYPE | WORK PROPOSED | # UNITS | GFA (m2) | EST CONST. VALUE
                  (one row, placed by x position; building type and work proposed can wrap
                  onto the next line)
  Location:       address (or N/A)
  Applicant:      name and address (left column)   Project Description: text (right column)
                  both columns can wrap onto further lines, and a block can run onto the next page.
"""
import csv
import re
import sys
from datetime import datetime
from pathlib import Path

import pdfplumber

DATE_RE = re.compile(r"^\d{2}/\d{2}/\d{4}$")
NUM_RE = re.compile(r"^-?[\d,]+(\.\d+)?$")
HEADER_BOTTOM = 95  # the page header (title, date range, column labels) ends above this
LINE_TOL = 2.5  # words within this many points vertically are on the same line

# x ranges (x0) of the columns in the permit's first line
FILE_MAX = 125
DATE_RANGE = (220, 290)
BUILDING_RANGE = (290, 436)
WORK_RANGE = (436, 568)
# the numbers are right-aligned; place them by their right edge (x1)
UNITS_X1 = (568, 615)
GFA_X1 = (615, 690)
VALUE_X1 = (690, 800)
# the Applicant / Project Description columns below it
APPLICANT_MAX = 410
DESCRIPTION_MIN = 495

COLUMNS = ["source_file", "file_number", "permit_code", "date_issued", "building_type",
           "work_proposed", "units", "gfa_m2", "est_const_value", "location", "applicant",
           "project_description"]


def lines_of(page):
    """Group a page's words (below the header) into lines, top to bottom."""
    words = [w for w in page.extract_words() if w["top"] > HEADER_BOTTOM]
    words.sort(key=lambda w: (w["top"], w["x0"]))
    lines = []
    for w in words:
        if lines and w["top"] - lines[-1][0]["top"] <= LINE_TOL:
            lines[-1].append(w)
        else:
            lines.append([w])
    return [sorted(line, key=lambda w: w["x0"]) for line in lines]


def join(words):
    return " ".join(w["text"] for w in words)


def in_x0(words, lo, hi):
    return [w for w in words if lo <= w["x0"] < hi]


def in_x1(words, lo, hi):
    return [w for w in words if lo < w["x1"] <= hi]


def number(text):
    return text.replace(",", "") if text else ""


def parse_report(path):
    records, totals = [], None
    rec, part = None, None  # part: which field continuation lines belong to
    with pdfplumber.open(path) as pdf:
        for page in pdf.pages:
            for line in lines_of(page):
                first = line[0]["text"]
                is_main = any(DATE_RE.match(w["text"]) and DATE_RANGE[0] <= w["x0"] < DATE_RANGE[1]
                              for w in line) and line[0]["x0"] < FILE_MAX
                if is_main:
                    rec = {c: "" for c in COLUMNS}
                    records.append(rec)
                    file_words = in_x0(line, 0, FILE_MAX)
                    rec["source_file"] = path.name
                    rec["file_number"] = join(file_words)
                    rec["permit_code"] = file_words[-1]["text"]
                    rec["date_issued"] = datetime.strptime(
                        join(in_x0(line, *DATE_RANGE)), "%m/%d/%Y").date().isoformat()
                    rec["building_type"] = join(in_x0(line, *BUILDING_RANGE))
                    rec["work_proposed"] = join(in_x0(line, *WORK_RANGE))
                    rest = [w for w in line if w["x0"] >= WORK_RANGE[1]]
                    rec["units"] = number(join(in_x1(rest, *UNITS_X1)))
                    rec["gfa_m2"] = number(join(in_x1(rest, *GFA_X1)))
                    rec["est_const_value"] = number(join(in_x1(rest, *VALUE_X1)))
                    part = "main"
                elif first == "Total" and line[0]["x0"] > 400 and all(NUM_RE.match(w["text"]) for w in line[1:]):
                    totals = {"units": number(join(in_x1(line, *UNITS_X1))),
                              "gfa_m2": number(join(in_x1(line, *GFA_X1))),
                              "est_const_value": number(join(in_x1(line, *VALUE_X1)))}
                elif rec is None:
                    raise ValueError(f"{path.name}: text before the first permit: {join(line)}")
                elif first == "Location:":
                    rec["location"] = join(line[1:])
                    part = "location"
                elif first == "Applicant:":
                    rec["applicant"] = join(in_x0(line[1:], 0, APPLICANT_MAX))
                    desc = in_x0(line, DESCRIPTION_MIN, 10_000)
                    rec["project_description"] = join(desc)
                    part = "applicant"
                elif part == "main":  # wrapped building type / work proposed
                    for field, rng in (("building_type", BUILDING_RANGE), ("work_proposed", WORK_RANGE)):
                        extra = join(in_x0(line, *rng))
                        if extra:
                            rec[field] = f"{rec[field]} {extra}".strip()
                    leftover = [w for w in line if not (BUILDING_RANGE[0] <= w["x0"] < WORK_RANGE[1])]
                    if leftover:
                        raise ValueError(f"{path.name}: unplaced text after {rec['file_number']}: {join(leftover)}")
                elif part == "location":
                    rec["location"] = f"{rec['location']} {join(line)}".strip()
                elif part == "applicant":
                    for field, words in (("applicant", in_x0(line, 0, APPLICANT_MAX)),
                                         ("project_description", in_x0(line, DESCRIPTION_MIN, 10_000))):
                        if words:
                            rec[field] = f"{rec[field]} {join(words)}".strip()
                    gap = in_x0(line, APPLICANT_MAX, DESCRIPTION_MIN)
                    if gap:
                        raise ValueError(f"{path.name}: unplaced text after {rec['file_number']}: {join(gap)}")
    for r in records:
        # The reports print a stray "ROLL" at the end of some descriptions (an empty roll-number field)
        r["project_description"] = re.sub(r"\s*\bROLL$", "", r["project_description"])
    return records, totals


def check_totals(name, records, totals):
    if totals is None:
        return f"{name}: no Total line found"
    out = []
    for field in ("units", "gfa_m2", "est_const_value"):
        got = sum(float(r[field]) for r in records if r[field])
        want = float(totals[field]) if totals[field] else 0.0
        if abs(got - want) > 0.5:
            out.append(f"{field} rows {got:,.2f} vs report {want:,.2f}")
    return "; ".join(out) or "totals match"


def main(folder, out_csv):
    files = sorted(Path(folder).glob("*Issuance Listing Reports/*.pdf"),
                   key=lambda p: datetime.strptime(p.stem, "%b%Y"))
    all_records = []
    for path in files:
        records, totals = parse_report(path)
        print(f"{path.name}: {len(records)} permits; {check_totals(path.name, records, totals)}")
        all_records.extend(records)
    with open(out_csv, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=COLUMNS)
        w.writeheader()
        w.writerows(all_records)
    print(f"{len(all_records)} permits written to {out_csv}")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
