"""Reproducible 2024 state health-insurance coverage and affordability index.

Inputs: ACS S2701 uninsured rates and Commonwealth Fund appendix tables 1A/1B.
The 0–100 score is a relative, research-defined percentile index across 50 states,
not a clinical-quality ranking or a percentage of a DLS threshold.
"""

import re
from pathlib import Path

import pandas as pd
import pdfplumber

# Shared with the existing education pipeline for now. When implementing DLS,
# move the generic state/percentile helpers into a common project module.
from prosperity.preprocessing.education import (
    STATE_FIPS,
    percent_rank_0_100,
    require_50_states,
)

YEAR = 2024
PDF_FILENAME = "healtcare_affordability_2024.pdf"  # Exact original filename


def load_uninsured(path: Path) -> pd.DataFrame:
    """Extract 2024 overall civilian uninsured estimates and MOEs from ACS S2701."""
    raw = pd.read_csv(path, encoding="utf-8-sig", dtype="string")
    if raw.empty or str(raw.at[0, "Label (Grouping)"]).strip() != (
        "Civilian noninstitutionalized population"
    ):
        raise ValueError(f"{path.name}: unexpected S2701 first-row label")

    records = []
    for name, fips in STATE_FIPS.items():
        estimate_col = f"{name}!!Percent Uninsured!!Estimate"
        moe_col = f"{name}!!Percent Uninsured!!Margin of Error"
        if estimate_col not in raw or moe_col not in raw:
            raise ValueError(f"{path.name}: missing columns for {name}")

        estimate = pd.to_numeric(
            raw.at[0, estimate_col].replace("%", "").strip(), errors="raise"
        )
        moe = pd.to_numeric(raw.at[0, moe_col].replace("±", "").strip(), errors="raise")
        records.append(
            {
                "state_fips": fips,
                "state_name": name,
                "uninsured_rate_pct": estimate,
                "uninsured_moe_pp": moe,
            }
        )

    result = pd.DataFrame(records)
    require_50_states(result, path.name)
    for col in ("uninsured_rate_pct", "uninsured_moe_pp"):
        if not result[col].between(0, 100).all():
            raise ValueError(f"{path.name}: {col} must be between 0 and 100")
    return result


def parse_insurance_cost_table(
    text: str,
    *,
    appendix: str,
    value_column: str,
) -> pd.DataFrame:
    """Read the 2024 combined premium+deductible column in appendix 1A or 1B.

    Each real state row has nine numerical cells: (2020, 2023, 2024) repeated
    for contribution, deductible, and their combined burden. Cell nine is used.
    """
    if appendix not in ("1A", "1B"):
        raise ValueError(f"Unsupported appendix: {appendix}")
    if f"APPENDIX TABLE {appendix}" not in text:
        raise ValueError(f"Expected appendix {appendix} was not found")
    if "2020 2023 2024 2020 2023 2024 2020 2023 2024" not in text:
        raise ValueError("PDF table has an unexpected year/header layout")

    records = []
    for line in text.splitlines():
        parts = line.split()
        if len(parts) < 10:
            continue
        numbers = parts[-9:]
        if not all(re.fullmatch(r"\d+(?:\.\d+)?%?", n) for n in numbers):
            continue
        state_name = " ".join(parts[:-9])
        if state_name not in STATE_FIPS:
            continue
        # All percentages are in percentage points, e.g. 9.4 means 9.4%.
        values = [float(n.rstrip("%")) for n in numbers]
        # 2024 premium + 2024 deductible ~= published combined 2024 burden.
        if abs(values[2] + values[5] - values[8]) > 0.151:
            raise ValueError(f"{appendix}: inconsistent 2024 totals for {state_name}")
        records.append({"state_fips": STATE_FIPS[state_name], value_column: values[8]})

    result = pd.DataFrame(records)
    if "state_fips" not in result.columns:
        raise ValueError(f"{appendix}: no state rows were extracted")
    require_50_states(result, f"Commonwealth Fund appendix {appendix}")
    if not result[value_column].between(0, 100).all():
        raise ValueError(f"{appendix}: unexpected cost burden values")
    return result


def load_insurance_cost_burdens(path: Path) -> pd.DataFrame:
    """Extract 2024 single (page 1) and family (page 2) cost-burden rates."""
    with pdfplumber.open(path) as pdf:
        if len(pdf.pages) < 2:
            raise ValueError(f"{path.name}: expected at least two appendix pages")
        single_text = pdf.pages[0].extract_text() or ""
        family_text = pdf.pages[1].extract_text() or ""

    single = parse_insurance_cost_table(
        single_text, appendix="1A", value_column="insurance_cost_single_pct"
    )
    family = parse_insurance_cost_table(
        family_text, appendix="1B", value_column="insurance_cost_family_pct"
    )
    return single.merge(family, on="state_fips", validate="one_to_one")


def validate_healthcare_inputs(df: pd.DataFrame) -> None:
    """Verify coverage, year, units, and completeness before scoring."""
    require_50_states(df, "healthcare inputs")
    if df.isna().any().any():
        raise ValueError(f"Missing healthcare values: {df.isna().sum().to_dict()}")
    if not df["year"].eq(YEAR).all():
        raise ValueError("Unexpected healthcare reference year")
    indicators = (
        "uninsured_rate_pct",
        "uninsured_moe_pp",
        "insurance_cost_single_pct",
        "insurance_cost_family_pct",
    )
    for col in indicators:
        if not df[col].between(0, 100).all():
            raise ValueError(f"{col}: value outside 0–100 range")


def build_healthcare_inputs(raw_dir: Path) -> pd.DataFrame:
    """Join 2024 ACS and Commonwealth Fund sources without creating scores."""
    uninsured = load_uninsured(raw_dir / "uninsured_2024.csv")
    costs = load_insurance_cost_burdens(raw_dir / PDF_FILENAME)
    df = uninsured.merge(costs, on="state_fips", how="left", validate="one_to_one")
    df.insert(2, "year", YEAR)
    df = df.sort_values("state_fips").reset_index(drop=True)
    validate_healthcare_inputs(df)
    return df


def score_healthcare(inputs: pd.DataFrame) -> pd.DataFrame:
    """Apply 50% coverage + 25% single-cost + 25% family-cost percentile weights."""
    df = inputs.copy()
    validate_healthcare_inputs(df)

    df["coverage_score"] = percent_rank_0_100(-df["uninsured_rate_pct"])
    df["single_affordability_score"] = percent_rank_0_100(
        -df["insurance_cost_single_pct"]
    )
    df["family_affordability_score"] = percent_rank_0_100(
        -df["insurance_cost_family_pct"]
    )
    df["affordability_score"] = (
        df["single_affordability_score"] + df["family_affordability_score"]
    ) / 2
    df["healthcare_score"] = (
        0.5 * df["coverage_score"] + 0.5 * df["affordability_score"]
    )
    df["healthcare_rank"] = (
        df["healthcare_score"].rank(method="min", ascending=False).astype(int)
    )
    if not df["healthcare_score"].between(0, 100).all():
        raise ValueError("Healthcare scores must be between 0 and 100")
    return df.sort_values("state_fips").reset_index(drop=True)


def build_healthcare_dataset(raw_dir: Path) -> pd.DataFrame:
    """Rebuild all three 2024 healthcare indicators and the selected index."""
    return score_healthcare(build_healthcare_inputs(raw_dir))


def main() -> None:
    """Run from repo root: uv run python -m prosperity.preprocessing.healthcare."""
    root = Path(__file__).resolve().parents[2]
    raw = root / "data/raw/decent-living-standards/access-to-health"
    output = root / "data/processed/health_metrics_2024.csv"
    df = build_healthcare_dataset(raw)
    output.parent.mkdir(parents=True, exist_ok=True)
    df.to_csv(output, index=False)
    print(f"Saved {df.shape[0]} states to {output}")
    print(
        df.nsmallest(5, "healthcare_rank")[
            ["state_name", "healthcare_score"]
        ].to_string(index=False)
    )


if __name__ == "__main__":
    main()
