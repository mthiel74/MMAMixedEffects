#!/usr/bin/env python3
"""Compare live Wolfram Satterthwaite/Kenward-Roger output to live R output."""

from __future__ import annotations

import csv
import json
from pathlib import Path


ROOT = Path(__file__).resolve().parent
WOLFRAM = ROOT / "wolfram-live-inference-results.csv"
R_RESULTS = ROOT / "r-extended-results.csv"
OUT = ROOT / "live-inference-comparison.csv"
SUMMARY = ROOT / "live-inference-summary.json"


def read_index(path: Path, include_convergence: bool = False):
    with path.open(newline="", encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    out = {}
    for row in rows:
        if row["Example"] not in {
            "sleepstudy-satterthwaite",
            "sleepstudy-kenward-roger",
        }:
            continue
        key = (row["Example"], row["Quantity"], row["Name"])
        value = float(row["Value"].replace("*^", "e"))
        converged = row.get("Converged", "TRUE").lower() == "true"
        out[key] = (value, converged) if include_convergence else value
    return out


r_values = read_index(R_RESULTS)
w_values = read_index(WOLFRAM, include_convergence=True)

tolerances = {
    "DegreesOfFreedom": 2e-3,
    "NumeratorDegreesOfFreedom": 1e-10,
    "Statistic": 2e-3,
    "PValue": 2e-8,
    "FScaling": 2e-6,
}

rows = []
for key, reference in sorted(r_values.items()):
    if key not in w_values:
        rows.append(
            {
                "Example": key[0],
                "Quantity": key[1],
                "Name": key[2],
                "ReferenceValue": reference,
                "WolframValue": "",
                "AbsoluteDifference": "",
                "Tolerance": tolerances[key[1]],
                "WolframConverged": False,
                "Pass": False,
            }
        )
        continue
    value, converged = w_values[key]
    difference = abs(value - reference)
    tolerance = tolerances[key[1]]
    rows.append(
        {
            "Example": key[0],
            "Quantity": key[1],
            "Name": key[2],
            "ReferenceValue": reference,
            "WolframValue": value,
            "AbsoluteDifference": difference,
            "Tolerance": tolerance,
            "WolframConverged": converged,
            "Pass": converged and difference <= tolerance,
        }
    )

with OUT.open("w", newline="", encoding="utf-8") as stream:
    writer = csv.DictWriter(stream, fieldnames=list(rows[0]))
    writer.writeheader()
    writer.writerows(rows)

summary = {
    "comparisons": len(rows),
    "passed": sum(bool(row["Pass"]) for row in rows),
    "failed": sum(not bool(row["Pass"]) for row in rows),
    "all_passed": all(bool(row["Pass"]) for row in rows),
}
SUMMARY.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
print(json.dumps(summary, indent=2))
raise SystemExit(0 if summary["all_passed"] else 1)
