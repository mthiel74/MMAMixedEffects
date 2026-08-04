#!/usr/bin/env python3
"""Compare generalized/residual-structure fits with the live R suite."""

from __future__ import annotations

import csv
import json
import math
from collections import defaultdict
from pathlib import Path


ROOT = Path(__file__).resolve().parent


def load(path: Path):
    with path.open(newline="", encoding="utf-8") as stream:
        return list(csv.DictReader(stream))


def number(value: str) -> float | None:
    try:
        result = float(value)
    except (TypeError, ValueError):
        return None
    return result if math.isfinite(result) else None


def index(rows):
    grouped = defaultdict(list)
    for row in rows:
        grouped[(row["Example"], row["Quantity"])].append(row)
    return grouped


def values(grouped, example, quantity):
    return [number(row["Value"]) for row in grouped[(example, quantity)]]


def one(grouped, example, quantity):
    entries = [value for value in values(grouped, example, quantity) if value is not None]
    return entries[0] if entries else None


def main() -> int:
    r = index(load(ROOT / "r-extended-results.csv"))
    wl_rows = load(ROOT / "wolfram-live-extended-results.csv")
    wl = index(wl_rows)
    examples = [
        "cbpp-binomial-laplace",
        "cbpp-binomial-aghq9",
        "poisson-exposure-aghq9",
        "gamma-log-glmm",
        "orthodont-compound-symmetry",
        "bodyweight-varpower-time",
    ]
    output = []
    for example in examples:
        rf = [v for v in values(r, example, "FixedEffect") if v is not None]
        wf = [v for v in values(wl, example, "FixedEffect") if v is not None]
        fixed_difference = max((abs(a - b) for a, b in zip(rf, wf)), default=0.0)

        rr = one(r, example, "RandomVariance")
        wr = one(wl, example, "RandomVariance")
        variance_difference = (
            abs(rr - wr) / max(abs(rr), 1e-12)
            if rr is not None and wr is not None and example != "orthodont-compound-symmetry"
            else None
        )

        rl = one(r, example, "LogLikelihood")
        wl_loglik = one(wl, example, "LogLikelihood")
        # lme4's nAGQ>1 reported logLik omits/changes discrete-response
        # constants. Estimates are comparable; normalized likelihoods are
        # checked independently and against glmmTMB where applicable.
        compare_loglik = example not in {
            "cbpp-binomial-aghq9", "poisson-exposure-aghq9"
        }
        loglik_difference = (
            abs(rl - wl_loglik)
            if compare_loglik and rl is not None and wl_loglik is not None else None
        )

        dispersion_difference = None
        if example == "gamma-log-glmm":
            r_sigma = one(r, example, "Dispersion")
            wl_phi = one(wl, example, "Dispersion")
            if r_sigma is not None and wl_phi is not None:
                dispersion_difference = abs(r_sigma - math.sqrt(wl_phi))

        variance_function_difference = None
        if example == "bodyweight-varpower-time":
            r_power = one(r, example, "VarianceFunction")
            wl_power = one(wl, example, "VarianceFunction")
            if r_power is not None and wl_power is not None:
                variance_function_difference = abs(r_power - wl_power)

        converged = any(
            row["Value"].strip().upper() == "TRUE"
            for row in wl[(example, "Converged")]
        )
        passed = (
            fixed_difference <= 1e-3
            and (variance_difference is None or variance_difference <= 2e-3)
            and (loglik_difference is None or loglik_difference <= 1e-3)
            and (dispersion_difference is None or dispersion_difference <= 1e-3)
            and (variance_function_difference is None or variance_function_difference <= 2e-3)
            and converged
        )
        output.append({
            "Example": example,
            "MaxFixedAbsoluteDifference": fixed_difference,
            "RandomVarianceRelativeDifference": variance_difference,
            "LogLikelihoodAbsoluteDifference": loglik_difference,
            "GammaSigmaAbsoluteDifference": dispersion_difference,
            "VarianceFunctionAbsoluteDifference": variance_function_difference,
            "WolframConverged": converged,
            "Pass": passed,
            "Note": (
                "lme4 AGHQ likelihood constant not compared" if not compare_loglik
                else "CS random-intercept/residual decomposition nonidentifiable"
                if example == "orthodont-compound-symmetry" else ""
            ),
        })

    fieldnames = list(output[0])
    with (ROOT / "live-extended-comparison.csv").open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=fieldnames)
        writer.writeheader()
        writer.writerows(output)
    summary = {
        "examples": len(output),
        "passed": sum(row["Pass"] for row in output),
        "failed": [row["Example"] for row in output if not row["Pass"]],
    }
    (ROOT / "live-extended-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps(summary, indent=2))
    return 0 if not summary["failed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
