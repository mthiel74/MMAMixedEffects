#!/usr/bin/env python3
"""Independent statsmodels reference for the treatment-by-time example."""

from __future__ import annotations

import json
from pathlib import Path

import numpy as np
import pandas as pd
import statsmodels
import statsmodels.formula.api as smf


ROOT = Path(__file__).resolve().parent
data = pd.read_csv(ROOT / "Data" / "treatment-time-iid.csv")
fit = smf.mixedlm(
    "response ~ time * treatment",
    data,
    groups=data["patient"].astype(str),
    re_formula="1",
).fit(reml=True, method=["lbfgs", "bfgs", "cg"], maxiter=3000)

beta = fit.fe_params.to_numpy(dtype=float)
fixed_names = list(fit.fe_params.index)
covariance = fit.cov_params().loc[fixed_names, fixed_names].to_numpy(dtype=float)
contrast = np.array([0.0, 0.0, 1.0, 5.0])
estimate = float(contrast @ beta)
standard_error = float(np.sqrt(contrast @ covariance @ contrast))
p_value = float(2.0 * __import__("scipy").stats.norm.sf(abs(estimate / standard_error)))

result = pd.DataFrame([{
    "Implementation": "Python-statsmodels",
    "Method": "REML",
    "FixedIntercept": beta[0],
    "FixedTime": beta[1],
    "FixedTreatment": beta[2],
    "FixedTreatmentTime": beta[3],
    "RandomInterceptVariance": float(np.asarray(fit.cov_re)[0, 0]),
    "ResidualVariance": float(fit.scale),
    "LogLikelihood": float(fit.llf),
    "FinalVisitContrast": estimate,
    "FinalVisitSE": standard_error,
    "FinalVisitPValue": p_value,
    "Converged": bool(fit.converged),
}])
result.to_csv(ROOT / "treatment-time-python.csv", index=False)
(ROOT / "treatment-time-python-metadata.json").write_text(
    json.dumps({
        "python": __import__("platform").python_version(),
        "statsmodels": statsmodels.__version__,
        "converged": bool(fit.converged),
    }, indent=2, sort_keys=True) + "\n",
    encoding="utf-8",
)
print(result.to_string(index=False))

