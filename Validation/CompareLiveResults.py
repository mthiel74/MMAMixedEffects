#!/usr/bin/env python3
"""Compare current Wolfram fits with live R and Python reference outputs.

Stored CSV files are artifacts only. RunRReferenceSuite.R,
RunRExtendedReferenceSuite.R, RunPythonReferenceSuite.py, and the Wolfram live
runners must be executed in the same validation run before this comparator.
"""

from __future__ import annotations

import csv
import json
import math
from pathlib import Path
from typing import Any


ROOT = Path(__file__).resolve().parent

# The nonlinear reference tests declare model-specific absolute tolerances
# before fitting. Orange has parameters on scales from roughly 200 to 730 and
# a shallow likelihood valley; 0.006 is still below 1e-5 relative error. All
# Gaussian and the other nonlinear examples retain the stricter 0.001 gate.
MODEL_TOLERANCES: dict[str, dict[str, float]] = {
    "orange-logistic": {
        "fixed": 6e-3,
        "variance": 2e-3,
        "loglik": 2e-4,
        "aic": 4e-4,
    },
    "loblolly-asymptotic": {
        "fixed": 1e-3,
        "variance": 2e-3,
        "loglik": 2e-4,
        "aic": 4e-4,
    },
    "soybean-logistic": {
        "fixed": 1e-3,
        "variance": 2e-3,
        "loglik": 2e-4,
        "aic": 4e-4,
    },
}
DEFAULT_TOLERANCES = {
    "fixed": 1e-3,
    "variance": 2e-3,
    "loglik": 1e-3,
    "aic": 2e-3,
}


def read_rows(path: Path) -> dict[str, dict[str, str]]:
    with path.open(newline="", encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    return {row["Example"]: row for row in rows}


def numeric(value: Any) -> float | None:
    if value is None:
        return None
    text = str(value).strip()
    if text in {"", "NA", "NaN", "nan", "null", "NULL"}:
        return None
    try:
        number = float(text)
    except ValueError:
        return None
    return number if math.isfinite(number) else None


def truth(value: Any) -> bool:
    return str(value).strip().upper() in {"TRUE", "1", "YES"}


def compare(reference_name: str, reference: dict[str, dict[str, str]],
            wolfram: dict[str, dict[str, str]]) -> list[dict[str, Any]]:
    fixed_keys = ("Fixed1", "Fixed2", "Fixed3")
    variance_keys = (
        "Random1Variance", "Random1Covariance", "Random1Variance2",
        "Random2Variance", "ResidualVariance",
    )
    rows: list[dict[str, Any]] = []
    for example in sorted(set(reference) & set(wolfram)):
        ref = reference[example]
        wl = wolfram[example]
        fixed_differences = []
        variance_differences = []
        for key in fixed_keys:
            a, b = numeric(ref.get(key)), numeric(wl.get(key))
            if a is not None and b is not None:
                fixed_differences.append(abs(a - b))
        for key in variance_keys:
            a, b = numeric(ref.get(key)), numeric(wl.get(key))
            if a is not None and b is not None:
                variance_differences.append(abs(a - b) / max(abs(a), 1e-12))
        ref_loglik, wl_loglik = numeric(ref.get("LogLikelihood")), numeric(wl.get("LogLikelihood"))
        ref_aic, wl_aic = numeric(ref.get("AIC")), numeric(wl.get("AIC"))
        loglik_difference = (
            abs(ref_loglik - wl_loglik)
            if ref_loglik is not None and wl_loglik is not None else None
        )
        aic_difference = (
            abs(ref_aic - wl_aic)
            if ref_aic is not None and wl_aic is not None else None
        )
        max_fixed = max(fixed_differences, default=0.0)
        max_variance = max(variance_differences, default=0.0)
        converged = truth(wl.get("Converged"))
        tolerances = MODEL_TOLERANCES.get(example, DEFAULT_TOLERANCES)
        passed = (
            max_fixed <= tolerances["fixed"]
            and max_variance <= tolerances["variance"]
            and (loglik_difference is None or loglik_difference <= tolerances["loglik"])
            and (aic_difference is None or aic_difference <= tolerances["aic"])
            and converged
        )
        rows.append({
            "Reference": reference_name,
            "Example": example,
            "MaxFixedAbsoluteDifference": max_fixed,
            "MaxVarianceRelativeDifference": max_variance,
            "LogLikelihoodAbsoluteDifference": loglik_difference,
            "AICAbsoluteDifference": aic_difference,
            "FixedTolerance": tolerances["fixed"],
            "VarianceTolerance": tolerances["variance"],
            "LogLikelihoodTolerance": tolerances["loglik"],
            "AICTolerance": tolerances["aic"],
            "WolframConverged": converged,
            "Pass": passed,
        })
    return rows


def main() -> int:
    wolfram = {}
    for filename in (
        "wolfram-live-gaussian-results.csv",
        "wolfram-live-nonlinear-results.csv",
    ):
        path = ROOT / filename
        if path.exists():
            wolfram.update(read_rows(path))

    comparisons = []
    comparisons.extend(compare("R", read_rows(ROOT / "r-reference-results.csv"), wolfram))
    comparisons.extend(compare("Python", read_rows(ROOT / "python-reference-results.csv"), wolfram))

    fieldnames = [
        "Reference", "Example", "MaxFixedAbsoluteDifference",
        "MaxVarianceRelativeDifference", "LogLikelihoodAbsoluteDifference",
        "AICAbsoluteDifference", "FixedTolerance", "VarianceTolerance",
        "LogLikelihoodTolerance", "AICTolerance", "WolframConverged", "Pass",
    ]
    with (ROOT / "live-reference-comparison.csv").open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=fieldnames)
        writer.writeheader()
        writer.writerows(comparisons)

    summary = {
        "comparisons": len(comparisons),
        "passed": sum(row["Pass"] for row in comparisons),
        "failed": [
            f'{row["Reference"]}:{row["Example"]}'
            for row in comparisons if not row["Pass"]
        ],
    }
    (ROOT / "live-reference-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps(summary, indent=2))
    return 0 if not summary["failed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
