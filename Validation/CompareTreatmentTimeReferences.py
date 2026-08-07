#!/usr/bin/env python3
"""Fail unless Wolfram agrees with live lme4 and statsmodels fits."""

from __future__ import annotations

import hashlib
import json
from pathlib import Path

import pandas as pd


ROOT = Path(__file__).resolve().parent
DATA_FILE = ROOT / "Data" / "treatment-time-iid.csv"
DATA_MD5 = hashlib.md5(DATA_FILE.read_bytes()).hexdigest()


def as_bool(value: object) -> bool:
    """Parse CSV booleans without treating the string 'False' as true."""
    if isinstance(value, bool):
        return value
    return str(value).strip().lower() in {"true", "1", "yes"}


def as_float(value: object) -> float:
    """Accept both Wolfram *^ and conventional e scientific notation."""
    return float(str(value).replace("*^", "e"))


wolfram = pd.read_csv(ROOT / "treatment-time-wolfram.csv").iloc[0]
references = {
    "R-lme4": pd.read_csv(ROOT / "treatment-time-r.csv").iloc[0],
    "Python-statsmodels": pd.read_csv(ROOT / "treatment-time-python.csv").iloc[0],
}

fixed_fields = [
    "FixedIntercept", "FixedTime", "FixedTreatment", "FixedTreatmentTime",
]
covariance_fields = [
    f"FixedCovariance{i}{j}" for i in range(1, 5) for j in range(1, 5)
]
interaction_fields = [
    "InteractionSE", "InteractionLowerNormal", "InteractionUpperNormal",
    "InteractionPValueNormal",
]
visit_contrast_fields = [f"Visit{visit}Contrast" for visit in range(6)]
visit_se_fields = [f"Visit{visit}SE" for visit in range(6)]
variance_fields = ["RandomInterceptVariance", "ResidualVariance"]
tolerances = {
    "fixed": 1e-5,
    "fixed_covariance": 2e-4,
    "log_likelihood": 2e-4,
    "contrast": 1e-5,
    "standard_error": 2e-4,
    "normal_p_value": 2e-4,
    "variance_relative": 5e-4,
    "inference_estimate": 1e-5,
    "inference_standard_error": 2e-4,
    "inference_df": 5e-3,
    "inference_p_value": 2e-5,
    "inference_interval": 5e-4,
}

rows: list[dict[str, object]] = []
for name, reference in references.items():
    fixed_difference = max(
        abs(as_float(wolfram[field]) - as_float(reference[field]))
        for field in fixed_fields
    )
    covariance_difference = max(
        abs(as_float(wolfram[field]) - as_float(reference[field]))
        for field in covariance_fields
    )
    interaction_se_difference = abs(
        as_float(wolfram["InteractionSE"]) - as_float(reference["InteractionSE"])
    )
    interaction_interval_difference = max(
        abs(as_float(wolfram[field]) - as_float(reference[field]))
        for field in interaction_fields[1:3]
    )
    interaction_p_difference = abs(
        as_float(wolfram["InteractionPValueNormal"])
        - as_float(reference["InteractionPValueNormal"])
    )
    contrast_difference = max(
        abs(as_float(wolfram[field]) - as_float(reference[field]))
        for field in visit_contrast_fields
    )
    visit_se_difference = max(
        abs(as_float(wolfram[field]) - as_float(reference[field]))
        for field in visit_se_fields
    )
    relative_variance = {
        field: abs(as_float(wolfram[field]) - as_float(reference[field])) /
        max(abs(as_float(reference[field])), 1e-12)
        for field in variance_fields
    }
    log_likelihood_difference = abs(
        as_float(wolfram["LogLikelihood"]) - as_float(reference["LogLikelihood"])
    )
    hash_matches = (
        str(wolfram["DataMD5"]).lower() == DATA_MD5
        and str(reference["DataMD5"]).lower() == DATA_MD5
    )
    versions_present = bool(str(wolfram["ImplementationVersion"]).strip()) and bool(
        str(reference["ImplementationVersion"]).strip()
    )
    passed = (
        fixed_difference <= tolerances["fixed"]
        and covariance_difference <= tolerances["fixed_covariance"]
        and interaction_se_difference <= tolerances["standard_error"]
        and interaction_interval_difference <= tolerances["inference_interval"]
        and interaction_p_difference <= tolerances["normal_p_value"]
        and contrast_difference <= tolerances["contrast"]
        and visit_se_difference <= tolerances["standard_error"]
        and max(relative_variance.values()) <= tolerances["variance_relative"]
        and log_likelihood_difference <= tolerances["log_likelihood"]
        and hash_matches and versions_present
        and as_bool(wolfram["Converged"])
        and as_bool(reference["Converged"])
    )
    rows.append({
        "Reference": name,
        "MaxFixedAbsoluteDifference": fixed_difference,
        "MaxFixedCovarianceAbsoluteDifference": covariance_difference,
        "InteractionSEAbsoluteDifference": interaction_se_difference,
        "InteractionIntervalAbsoluteDifference": interaction_interval_difference,
        "InteractionPValueAbsoluteDifference": interaction_p_difference,
        "MaxVisitContrastAbsoluteDifference": contrast_difference,
        "MaxVisitSEAbsoluteDifference": visit_se_difference,
        "RandomVarianceRelativeDifference":
            relative_variance["RandomInterceptVariance"],
        "ResidualVarianceRelativeDifference":
            relative_variance["ResidualVariance"],
        "LogLikelihoodAbsoluteDifference": log_likelihood_difference,
        "DataHashMatches": hash_matches,
        "VersionsPresent": versions_present,
        "Pass": passed,
    })

pd.DataFrame(rows).to_csv(ROOT / "treatment-time-comparison.csv", index=False)

wolfram_inference = pd.read_csv(
    ROOT / "treatment-time-inference-wolfram.csv"
)
r_inference = pd.read_csv(ROOT / "treatment-time-inference-r.csv")
inference_rows: list[dict[str, object]] = []
for method in ("Satterthwaite", "KenwardRoger"):
    for parameter in ("FinalVisit", "Interaction"):
        wolfram_row = wolfram_inference[
            (wolfram_inference["Method"] == method)
            & (wolfram_inference["Parameter"] == parameter)
        ].iloc[0]
        r_row = r_inference[
            (r_inference["Method"] == method)
            & (r_inference["Parameter"] == parameter)
        ].iloc[0]
        differences = {
            field: abs(as_float(wolfram_row[field]) - as_float(r_row[field]))
            for field in ("Estimate", "SE", "DF", "PValue", "Lower", "Upper")
        }
        passed = (
            differences["Estimate"] <= tolerances["inference_estimate"]
            and differences["SE"] <= tolerances["inference_standard_error"]
            and differences["DF"] <= tolerances["inference_df"]
            and differences["PValue"] <= tolerances["inference_p_value"]
            and max(differences["Lower"], differences["Upper"])
                <= tolerances["inference_interval"]
            and as_bool(wolfram_row["Converged"])
            and as_bool(r_row["Converged"])
        )
        inference_rows.append({
            "Method": method,
            "Parameter": parameter,
            "EstimateAbsoluteDifference": differences["Estimate"],
            "SEAbsoluteDifference": differences["SE"],
            "DFAbsoluteDifference": differences["DF"],
            "PValueAbsoluteDifference": differences["PValue"],
            "IntervalAbsoluteDifference": max(
                differences["Lower"], differences["Upper"]
            ),
            "Pass": passed,
        })

pd.DataFrame(inference_rows).to_csv(
    ROOT / "treatment-time-inference-comparison.csv", index=False
)
failed = [str(row["Reference"]) for row in rows if not row["Pass"]]
inference_failed = [
    f'{row["Method"]}:{row["Parameter"]}'
    for row in inference_rows if not row["Pass"]
]
summary = {
    "data_md5": DATA_MD5,
    "comparisons": len(rows),
    "passed": sum(as_bool(row["Pass"]) for row in rows),
    "failed": failed,
    "inference_comparisons": len(inference_rows),
    "inference_passed": sum(as_bool(row["Pass"]) for row in inference_rows),
    "inference_failed": inference_failed,
    "tolerances": tolerances,
}
(ROOT / "treatment-time-summary.json").write_text(
    json.dumps(summary, indent=2, sort_keys=True) + "\n", encoding="utf-8"
)
print(json.dumps(summary, indent=2, sort_keys=True))
raise SystemExit(0 if not failed and not inference_failed else 1)
