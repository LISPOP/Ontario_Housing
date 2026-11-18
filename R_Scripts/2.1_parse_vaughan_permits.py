"""Parse Vaughan's Monthly Building Permit Issuance Reports (PDF) into one CSV.

Source: https://www.vaughan.ca/about-city-vaughan/departments/building-standards/building-permit-reports
The 2021 and 2022 monthly reports (20210101.pdf to 20221201.pdf) were downloaded by hand
into Data/Building_permit_data/Vaughan. The site blocks scripted downloads, so the PDFs
have to be saved from a browser.

Requires pdfplumber (pip install pdfplumber). Run from the project folder:
  python R_Scripts/2.1_parse_vaughan_permits.py Data/Building_permit_data/Vaughan Data/Building_permit_data/Vaughan/vaughan_permits_2021_2022.csv

It prints, for each report, the number of permits read and the report's own
"Total Records" count; the two should match. A permit listed once per owner is
combined into one row (listings_in_report says how many listings it came from).

Each permit in a report is a fixed block:
  header labels   Permit Number | Issued | Type of Building | Type of Work | Estimated Value | Units Created | Area | City Block
  values          (one row, placed by x position)
  Owner:          name   , street   city   province   postal code
  Project Address/Legal Description:   address  postal code | Unit: n | legal description
  Project Description:   text (one run, may contain line breaks and run off the page) | Print Flag: Y/N
Labels sit 0.8 pt above the values on the same line, so lines are matched by height.
Long descriptions overflow to the right instead of wrapping, so text is grouped into
runs in content-stream order rather than by x position.
"""
import csv
import re
import sys
from datetime import datetime
from pathlib import Path

import pdfplumber

# e.g. 21 103870 000 01-A, 18 0001678 000 03-A, 22 112672 FST 00-C, 15 001080 000 R1-A
PERMIT_RE = re.compile(r"^\d{2} \d{6,7} [0-9A-Z]{3} [0-9A-Z]{2}-[A-Z]+$")
HEADER_FIELDS = [  # (field, x0 from, x0 to) for the row of values under the header labels
    ("issued_date", 110, 175),
    # A long building type can run up to the Type of Work column, which starts at x = 312
    ("building_type", 175, 311.5),
    ("work_type", 311.5, 440),
    ("estimated_value", 440, 520),
    ("units_created", 520, 600),
    ("area", 600, 660),
    ("city_block", 660, 730),
]
COLUMNS = [
    "report_month", "permit_number", "permit_type_code", "issued_date", "building_type", "work_type",
    "estimated_value", "units_created", "area", "city_block",
    "owner_name", "owner_street", "owner_city", "owner_province", "owner_postal_code", "owner_address_raw",
    "project_address", "project_postal_code", "unit", "legal_description",
    "project_description", "print_flag", "source_file", "source_page",
]


def is_bold(c):
    return "Bold" in c["fontname"]


def runs_on_page(page):
    """Group characters into runs of text in content-stream order."""
    runs, cur = [], None
    for c in page.chars:
        if cur is not None and (
            abs(c["top"] - cur["top"]) > 0.3
            or is_bold(c) != cur["bold"]
            or c["x0"] < cur["x1"] - 0.5
            or c["x0"] - cur["x1"] > 6
        ):
            runs.append(cur)
            cur = None
        if cur is None:
            cur = {"top": c["top"], "x0": c["x0"], "x1": c["x1"], "bold": is_bold(c), "text": "", "chars": []}
        cur["text"] += c["text"]
        cur["chars"].append(c)
        cur["x1"] = max(cur["x1"], c["x1"])
    if cur is not None:
        runs.append(cur)
    for r in runs:
        # Line breaks inside a field (descriptions, several legal descriptions) are \r or \n
        r["text"] = r["text"].replace("\r", "\n")
    return [r for r in runs if r["text"].strip()]


def label_of(run):
    t = run["text"].strip()
    if run["bold"] and t.startswith("Owner:"):
        return "owner"
    if run["bold"] and t.startswith("Project Address"):
        return "address"
    if run["bold"] and t.startswith("Unit:"):
        return "unit_label"
    if run["bold"] and t.startswith("Project Description"):
        return "description"
    if t.startswith("Print Flag:"):
        return "print_flag_label"
    return None


def squish(s):
    return re.sub(r"\s+", " ", s).strip()


def clean_postal(s):
    """Standard 'A1A 1A1' when the code is valid apart from case, spacing or a hyphen."""
    s = squish(s)
    m = re.fullmatch(r"([A-Za-z]\d[A-Za-z])[ -]?(\d[A-Za-z]\d)", s)
    return f"{m.group(1)} {m.group(2)}".upper() if m else s


def split_owner(raw):
    """'Name    , street   city   province   postal': the parts are separated by three or
    more spaces (a street can contain two). Missing parts stay blank."""
    # The name ends at the first comma that has spaces before it (or at a leading
    # comma when there is no name); company names can contain ", " themselves
    m = re.search(r"(?:^|\s+),\s", raw)
    if not m:
        return squish(raw), "", "", "", ""
    name, rest = raw[:m.start()], raw[m.end():]
    parts = [p.strip() for p in re.split(r"\s{3,}", rest.strip()) if p.strip()]
    # Read from the end: postal code, province, city; everything before is the street
    postal = parts.pop() if len(parts) > 1 and re.search(r"\d", parts[-1]) and len(squish(parts[-1])) <= 8 else ""
    province = ""
    if len(parts) >= 3 or (len(parts) == 2 and re.fullmatch(r"(?i)[A-Z]{2}|ontario|on - ontario|quebec|alberta", squish(parts[-1]))):
        province = parts.pop()
    city = parts.pop() if len(parts) >= 2 else ""
    street = " ".join(parts)
    if not city:
        # A unit or suite is followed by the city with only one space between them,
        # e.g. "2810 Major Mackenzie Dr Bldg C Vaughan" or "9750 Weston Rd  18, 19, 20 Vaughan"
        u = re.match(r"^(?P<street>.*?(?:\s(?:Unit|Suite|Ste|Bldg|Building|PO Box|P\.O\. Box|Box)\.?\s*#?[\w-]+"
                     r"|\s{2,}#?\d[\d,&\s-]*?))\s+(?P<city>[A-Za-z][A-Za-z .'-]*)$", street, flags=re.I)
        if u:
            street, city = u.group("street"), u.group("city")
    return squish(name), squish(street), squish(city).rstrip(","), squish(province), clean_postal(postal)


def split_address(raw):
    """'address  postal': the postal code follows two or more spaces."""
    parts = [p for p in re.split(r"\s{2,}", raw.strip()) if p.strip()]
    if len(parts) > 1 and re.search(r"\d", parts[-1]) and len(squish(parts[-1])) <= 8:
        return squish(" ".join(parts[:-1])), clean_postal(parts[-1])
    return squish(raw), ""


def join_lines(s):
    return " | ".join(squish(p) for p in s.split("\n") if p.strip())


def to_number(s):
    s = s.strip().replace("$", "").replace(",", "")
    return s if s else ""


def parse_report(path):
    records, total_records = [], None
    month = datetime.strptime(path.stem[:6], "%Y%m").strftime("%Y-%m")
    rec = None
    with pdfplumber.open(path) as pdf:
        for pn, page in enumerate(pdf.pages, start=1):
            runs = runs_on_page(page)
            # Page furniture: the report heading on page 1, "Page x of y" footers, totals
            runs = [r for r in runs if not (pn == 1 and r["top"] < 115) and not r["text"].strip().startswith("Page ")]
            for r in runs:
                if r["text"].strip().startswith("Total Records"):
                    total = [s for s in runs if abs(s["top"] - r["top"]) < 1.5 and s["x0"] > r["x1"]]
                    total_records = int(total[0]["text"].strip()) if total else None
            runs = [r for r in runs if not r["text"].strip().startswith("Total Records")
                    and not (total_records is not None and r["text"].strip() == str(total_records) and r["x0"] > 715)]
            labels = [(label_of(r), r) for r in runs if label_of(r)]
            permit_tops = [r["top"] for r in runs if not r["bold"] and r["x0"] < 20 and PERMIT_RE.match(r["text"].strip())]
            # Values on a permit's row can sit a fraction of a point above the permit
            # number, so each row is sorted as one line, permit number first
            def row_top(r):
                near = [t for t in permit_tops if abs(r["top"] - t) < 0.3]
                return near[0] if near else r["top"]
            for r in sorted(runs, key=lambda r: (row_top(r), r["x0"])):
                text = r["text"].strip()
                # Labels are skipped; values are regular type except the unit number, which is bold
                if label_of(r) or (r["bold"] and not any(0.3 < r["top"] - lr["top"] <= 1.5 for _, lr in labels)):
                    continue
                # Row of values under the header labels
                if any(abs(r["top"] - t) < 0.3 for t in permit_tops):
                    if r["x0"] < 20 and PERMIT_RE.match(text):
                        rec = {c: "" for c in COLUMNS}
                        rec.update(report_month=month, permit_number=text, permit_type_code=text.split("-")[-1],
                                   source_file=path.name, source_page=pn)
                        records.append(rec)
                        continue
                    # A long building type can run straight into the Type of Work with no
                    # gap (e.g. "Barn/Shed/Greenhouse (Agricultural" then "New"), so a run
                    # is split where it crosses into the Type of Work column. Other columns
                    # are separate runs and are placed by where they start.
                    pieces = [[c for c in r["chars"] if c["x0"] < 311.5], [c for c in r["chars"] if c["x0"] >= 311.5]]
                    for piece in pieces:
                        value = "".join(c["text"] for c in piece)
                        if not value.strip():
                            continue
                        x0 = piece[0]["x0"]
                        for field, lo, hi in HEADER_FIELDS:
                            if lo <= x0 < hi:
                                rec[field] = squish(rec[field] + " " + value)
                    continue
                if rec is None:
                    continue
                # Other lines: the label just above this value says what it is
                line = [lab for lab, lr in labels if 0 <= r["top"] - lr["top"] <= 1.5]
                if "owner" in line and r["x0"] >= 190:
                    rec["owner_address_raw"] = (rec["owner_address_raw"] + " " + r["text"]).strip()
                elif "address" in line:
                    if r["x0"] < 400:
                        rec["project_address"] = (rec["project_address"] + " " + r["text"]).strip()
                    elif r["x0"] < 465:
                        rec["unit"] = (rec["unit"] + " " + text).strip()
                    else:
                        rec["legal_description"] = (rec["legal_description"] + " | " + join_lines(r["text"])).strip(" |")
                elif "description" in line:
                    if r["x0"] >= 695 and text in ("Y", "N"):
                        rec["print_flag"] = text
                    else:
                        rec["project_description"] = (rec["project_description"] + " | " + join_lines(r["text"])).strip(" |")
                else:
                    rec.setdefault("_unplaced", []).append((pn, round(r["top"], 1), round(r["x0"], 1), text))
    for rec in records:
        name, street, city, prov, postal = split_owner(rec["owner_address_raw"])
        rec.update(owner_name=name, owner_street=street, owner_city=city, owner_province=prov, owner_postal_code=postal)
        rec["owner_address_raw"] = squish(rec["owner_address_raw"])
        for field in ("building_type", "work_type", "unit", "city_block"):
            rec[field] = squish(rec[field])
        rec["project_address"], rec["project_postal_code"] = split_address(rec["project_address"])
        rec["issued_date"] = datetime.strptime(rec["issued_date"], "%m/%d/%Y").strftime("%Y-%m-%d") if rec["issued_date"] else ""
        rec["estimated_value"] = to_number(rec["estimated_value"])
        rec["area"] = to_number(rec["area"])
        rec["units_created"] = to_number(rec["units_created"])
    return records, total_records


def main(folder, out):
    all_records, problems = [], []
    for path in sorted(Path(folder).glob("20[0-9][0-9][01][0-9]01*.pdf")):
        records, total = parse_report(path)
        unplaced = sum(len(r.get("_unplaced", [])) for r in records)
        print(f"{path.name}: {len(records)} permits, report says {total}, unplaced text runs {unplaced}")
        if total != len(records):
            problems.append(path.name)
        for r in records:
            for item in r.pop("_unplaced", []):
                print("  unplaced:", r["permit_number"], item)
        all_records.extend(records)
    # A permit with several owners is listed once per owner in the same report.
    # Keep one row per permit, with the distinct values of any field that differs
    # (owners, print flag) joined by " ; ".
    grouped = {}
    for r in all_records:
        grouped.setdefault((r["report_month"], r["permit_number"]), []).append(r)
    combined = []
    for rows in grouped.values():
        row = dict(rows[0])
        for c in COLUMNS:
            values = list(dict.fromkeys(str(r[c]) for r in rows if str(r[c]) != ""))
            row[c] = " ; ".join(values) if c != "source_page" else values[0]
        row["listings_in_report"] = len(rows)
        combined.append(row)
    print(f"{len(all_records)} listings, {len(combined)} permits after combining listings of the same permit")
    all_records = combined
    all_records.sort(key=lambda r: (r["issued_date"], r["permit_number"]))
    with open(out, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=COLUMNS + ["listings_in_report"])
        w.writeheader()
        w.writerows(all_records)
    print(f"Wrote {len(all_records)} permits to {out}")
    if problems:
        print("Count mismatch in:", ", ".join(problems))


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
