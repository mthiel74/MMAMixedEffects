"""Live statsmodels reference fits for MMAMixedEffects validation.

This script deliberately refits the models on every run.  Its CSV is an
artifact consumed by the comparison runner, never a substitute for a live run.
"""

from __future__ import annotations

import csv
import json
import platform
from pathlib import Path

import numpy as np
import pandas as pd
import scipy
import statsmodels
import statsmodels.formula.api as smf


ROOT = Path(__file__).resolve().parent
DATA = ROOT / "Data"


def scalar(value: object) -> float:
    return float(np.asarray(value).reshape(-1)[0])


def fit_row(
    example: str,
    frame: pd.DataFrame,
    formula: str,
    group: str,
    *,
    re_formula: str = "1",
    reml: bool = True,
) -> dict[str, object]:
    model = smf.mixedlm(
        formula,
        frame,
        groups=frame[group].astype(str),
        re_formula=re_formula,
    )
    result = model.fit(reml=reml, method=["lbfgs", "bfgs", "cg"], maxiter=3000)
    covariance = np.asarray(result.cov_re, dtype=float)
    fixed = np.asarray(result.fe_params, dtype=float)
    return {
        "Example": example,
        "Method": "REML" if reml else "ML",
        "Observations": int(result.nobs),
        "Converged": bool(result.converged),
        "Fixed1": fixed[0] if len(fixed) > 0 else "",
        "Fixed2": fixed[1] if len(fixed) > 1 else "",
        "Fixed3": fixed[2] if len(fixed) > 2 else "",
        "Random1Variance": covariance[0, 0],
        "Random1Covariance": covariance[0, 1] if covariance.shape[0] > 1 else "",
        "Random1Variance2": covariance[1, 1] if covariance.shape[0] > 1 else "",
        "ResidualVariance": scalar(result.scale),
        "LogLikelihood": scalar(result.llf),
        "AIC": scalar(result.aic) if np.isfinite(result.aic) else "",
    }


def main() -> None:
    sleep = pd.read_csv(DATA / "sleepstudy.csv")
    orthodont = pd.read_csv(DATA / "orthodont.csv")
    rail = pd.read_csv(DATA / "rail.csv")
    dyestuff = pd.read_csv(DATA / "dyestuff.csv")

    rows = [
        fit_row(
            "sleepstudy-correlated-reml",
            sleep,
            "Reaction ~ Days",
            "Subject",
            re_formula="1 + Days",
            reml=True,
        ),
        fit_row(
            "sleepstudy-correlated-ml",
            sleep,
            "Reaction ~ Days",
            "Subject",
            re_formula="1 + Days",
            reml=False,
        ),
        fit_row(
            "sleepstudy-random-intercept",
            sleep,
            "Reaction ~ Days",
            "Subject",
            re_formula="1",
            reml=True,
        ),
        fit_row(
            "orthodont-correlated",
            orthodont,
            "distance ~ age",
            "Subject",
            re_formula="1 + age",
            reml=True,
        ),
        fit_row(
            "rail-random-intercept",
            rail,
            "travel ~ 1",
            "Rail",
            re_formula="1",
            reml=True,
        ),
        fit_row(
            "dyestuff-random-intercept-ml",
            dyestuff,
            "Yield ~ 1",
            "Batch",
            re_formula="1",
            reml=False,
        ),
    ]

    output = ROOT / "python-reference-results.csv"
    with output.open("w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)

    metadata = {
        "python": platform.python_version(),
        "statsmodels": statsmodels.__version__,
        "numpy": np.__version__,
        "scipy": scipy.__version__,
        "pandas": pd.__version__,
        "models": len(rows),
        "allConverged": all(bool(row["Converged"]) for row in rows),
    }
    (ROOT / "python-reference-metadata.json").write_text(
        json.dumps(metadata, indent=2, sort_keys=True) + "\n", encoding="utf-8"
    )
    print(pd.DataFrame(rows).to_string(index=False))
    print(json.dumps(metadata, sort_keys=True))


if __name__ == "__main__":
    main()
