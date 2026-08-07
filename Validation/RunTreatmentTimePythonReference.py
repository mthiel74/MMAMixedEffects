#!/usr/bin/env python3
"""Independent statsmodels reference for the treatment-by-time example."""

from __future__ import annotations

import hashlib
import json
import platform
from pathlib import Path

import numpy as np
import pandas as pd
import scipy
from scipy import stats
import statsmodels
import statsmodels.formula.api as smf


ROOT = Path(__file__).resolve().parent
DATA_FILE = ROOT / "Data" / "treatment-time-iid.csv"
DATA_MD5 = hashlib.md5(DATA_FILE.read_bytes()).hexdigest()
data = pd.read_csv(DATA_FILE)
fit = smf.mixedlm(
    "response ~ time * treatment",
    data,
    groups=data["patient"].astype(str),
    re_formula="1",
).fit(reml=True, method=["lbfgs", "bfgs", "cg"], maxiter=3000)

beta = fit.fe_params.to_numpy(dtype=float)
fixed_names = list(fit.fe_params.index)
covariance = fit.cov_params().loc[fixed_names, fixed_names].to_numpy(dtype=float)


def normal_summary(contrast: np.ndarray) -> dict[str, float]:
    estimate = float(contrast @ beta)
    standard_error = float(np.sqrt(contrast @ covariance @ contrast))
    p_value = float(2.0 * stats.norm.sf(abs(estimate / standard_error)))
    return {"Estimate": estimate, "SE": standard_error, "PValue": p_value}


visits = range(6)
visit_summaries = {
    visit: normal_summary(np.array([0.0, 0.0, 1.0, float(visit)]))
    for visit in visits
}
interaction = normal_summary(np.array([0.0, 0.0, 0.0, 1.0]))

result: dict[str, object] = {
    "Implementation": "Python-statsmodels",
    "ImplementationVersion": statsmodels.__version__,
    "RuntimeVersion": platform.python_version(),
    "Method": "REML",
    "DataMD5": DATA_MD5,
    "FixedIntercept": beta[0],
    "FixedTime": beta[1],
    "FixedTreatment": beta[2],
    "FixedTreatmentTime": beta[3],
}
for i in range(4):
    for j in range(4):
        result[f"FixedCovariance{i + 1}{j + 1}"] = covariance[i, j]
result.update({
    "InteractionSE": interaction["SE"],
    "InteractionLowerNormal": beta[3] - 1.96 * interaction["SE"],
    "InteractionUpperNormal": beta[3] + 1.96 * interaction["SE"],
    "InteractionPValueNormal": interaction["PValue"],
})
for visit, summary in visit_summaries.items():
    result[f"Visit{visit}Contrast"] = summary["Estimate"]
    result[f"Visit{visit}SE"] = summary["SE"]
result.update({
    "RandomInterceptVariance": float(np.asarray(fit.cov_re)[0, 0]),
    "ResidualVariance": float(fit.scale),
    "LogLikelihood": float(fit.llf),
    "FinalVisitContrast": visit_summaries[5]["Estimate"],
    "FinalVisitSE": visit_summaries[5]["SE"],
    "FinalVisitPValue": visit_summaries[5]["PValue"],
    "Converged": bool(fit.converged),
})

frame = pd.DataFrame([result])
frame.to_csv(ROOT / "treatment-time-python.csv", index=False)
(ROOT / "treatment-time-python-metadata.json").write_text(
    json.dumps({
        "python": platform.python_version(),
        "numpy": np.__version__,
        "pandas": pd.__version__,
        "scipy": scipy.__version__,
        "statsmodels": statsmodels.__version__,
        "data_md5": DATA_MD5,
        "converged": bool(fit.converged),
    }, indent=2, sort_keys=True) + "\n",
    encoding="utf-8",
)
print(frame.to_string(index=False))
raise SystemExit(0 if fit.converged else 1)
