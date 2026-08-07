#!/usr/bin/env python3
"""Fail unless Wolfram agrees with live lme4 and statsmodels fits."""

from __future__ import annotations

import json
import math
from pathlib import Path

import pandas as pd


ROOT = Path(__file__).resolve().parent
wolfram = pd.read_csv(ROOT / "treatment-time-wolfram.csv").iloc[0]
references = {
    "R-lme4": pd.read_csv(ROOT / "treatment-time-r.csv").iloc[0],
    "Python-statsmodels": pd.read_csv(ROOT / "treatment-time-python.csv").iloc[0],
}

absolute_fields = [
    "FixedIntercept", "FixedTime", "FixedTreatment", "FixedTreatmentTime",
    "LogLikelihood", "FinalVisitContrast", "FinalVisitSE",
]
variance_fields = ["RandomInterceptVariance", "ResidualVariance"]
tolerances = {
    "fixed": 1e-5,
    "log_likelihood": 2e-4,
    "contrast": 1e-5,
    "contrast_se": 2e-4,
    "variance_relative": 5e-4,
}

rows: list[dict[str, object]] = []
for name, reference in references.items():
    differences = {field: abs(float(wolfram[field]) - float(reference[field]))
                   for field in absolute_fields}
    relative = {
        field: abs(float(wolfram[field]) - float(reference[field])) /
               max(abs(float(reference[field])), 1e-12)
        for field in variance_fields
    }
    passed = (
        max(differences[field] for field in absolute_fields[:4]) <= tolerances["fixed"]
        and differences["LogLikelihood"] <= tolerances["log_likelihood"]
        and differences["FinalVisitContrast"] <= tolerances["contrast"]
        and differences["FinalVisitSE"] <= tolerances["contrast_se"]
        and max(relative.values()) <= tolerances["variance_relative"]
        and bool(wolfram["Converged"])
        and bool(reference["Converged"])
    )
    rows.append({
        "Reference": name,
        "MaxFixedAbsoluteDifference": max(differences[field] for field in absolute_fields[:4]),
        "RandomVarianceRelativeDifference": relative["RandomInterceptVariance"],
        "ResidualVarianceRelativeDifference": relative["ResidualVariance"],
        "LogLikelihoodAbsoluteDifference": differences["LogLikelihood"],
        "FinalVisitContrastAbsoluteDifference": differences["FinalVisitContrast"],
        "FinalVisitSEAbsoluteDifference": differences["FinalVisitSE"],
        "Pass": passed,
    })

pd.DataFrame(rows).to_csv(ROOT / "treatment-time-comparison.csv", index=False)
summary = {
    "comparisons": len(rows),
    "passed": sum(bool(row["Pass"]) for row in rows),
    "failed": [str(row["Reference"]) for row in rows if not row["Pass"]],
    "tolerances": tolerances,
}
(ROOT / "treatment-time-summary.json").write_text(
    json.dumps(summary, indent=2, sort_keys=True) + "\n", encoding="utf-8"
)
print(json.dumps(summary, indent=2, sort_keys=True))
raise SystemExit(0 if not summary["failed"] else 1)

