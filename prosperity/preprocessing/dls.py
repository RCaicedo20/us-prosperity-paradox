"""Build the 2024-centered DLS indicators for the 50 US states.

The dataset combines two precomputed, project-defined relative scores
(education and healthcare) with two original measures (food insecurity and
income inequality). It does NOT calculate an overall DLS score or assert
that the indicators fully implement the Decent Living Standards framework.

Periods:
    Education and healthcare: 2024-centered inputs.
    Gini: ACS 2024.
    Food insecurity: USDA pooled 2022–2024 household estimate.
"""

from pathlib import Path

import pandas as pd

from prosperity.preprocessing.education import STATE_FIPS, require_50_states

YEAR = 2024
FOOD_INSECURITY_PERIOD = "2022-2024"

# USPS two-letter state abbreviations in the USDA file -> canonical two-digit FIPS.
# Intentionally exclude DC, the national aggregate, and territories.
STATE_ABBR_TO_FIPS = {
    "AL": "01",
    "AK": "02",
    "AZ": "04",
    "AR": "05",
    "CA": "06",
    "CO": "08",
    "CT": "09",
    "DE": "10",
    "FL": "12",
    "GA": "13",
    "HI": "15",
    "ID": "16",
    "IL": "17",
    "IN": "18",
    "IA": "19",
    "KS": "20",
    "KY": "21",
    "LA": "22",
    "ME": "23",
    "MD": "24",
    "MA": "25",
    "MI": "26",
    "MN": "27",
    "MS": "28",
    "MO": "29",
    "MT": "30",
    "NE": "31",
    "NV": "32",
    "NH": "33",
    "NJ": "34",
    "NM": "35",
    "NY": "36",
    "NC": "37",
    "ND": "38",
    "OH": "39",
    "OK": "40",
    "OR": "41",
    "PA": "42",
    "RI": "44",
    "SC": "45",
    "SD": "46",
    "TN": "47",
    "TX": "48",
    "UT": "49",
    "VT": "50",
    "VA": "51",
    "WA": "53",
    "WV": "54",
    "WI": "55",
    "WY": "56",
}

FIPS_TO_NAME = {fips: name for name, fips in STATE_FIPS.items()}

FOOD_COLUMNS = [
    "food_insecurity_pct",
    "food_insecurity_moe_pp",
    "very_low_food_security_pct",
    "very_low_food_security_moe_pp",
]

DLS_COLUMNS = [
    "state_fips",
    "state_name",
    "year",
    "education_score",
    "healthcare_score",
    *FOOD_COLUMNS,
    "gini_coefficient",
    "gini_moe",
    "food_insecurity_period",
]


def _validate_geography(df: pd.DataFrame, source: str) -> None:
    """Check canonical FIPS coverage and ensure names refer to those FIPS."""
    require_50_states(df, source)
    if "state_name" in df:
        mismatched = df["state_name"] != df["state_fips"].map(FIPS_TO_NAME)
        if mismatched.isna().any() or mismatched.any():
            raise ValueError(f"{source}: state names do not match FIPS identifiers")


def _check_numeric_bounds(
    df: pd.DataFrame, column: str, lower: float, upper: float
) -> None:
    """Validate numeric, non-missing values within the expected units."""
    if df[column].isna().any() or not df[column].between(lower, upper).all():
        raise ValueError(f"{column}: missing or outside [{lower}, {upper}]")


def load_food_insecurity(path: Path) -> pd.DataFrame:
    """Read USDA ERS 2022–2024 household food-security prevalence and MOEs.

    'Map Data' worksheet columns A, D, F, G, I contain state abbreviation,
    food insecurity %, its 90% MOE (percentage points), very low food-security
    %, and its 90% MOE. The workbook includes aggregates and footnotes.
    """
    raw = pd.read_excel(
        path,
        sheet_name="Map Data",
        header=1,
        usecols="A,D,F,G,I",
    )
    raw.columns = ["state_abbr", *FOOD_COLUMNS]
    raw["state_abbr"] = raw["state_abbr"].astype("string").str.strip().str.upper()
    raw = raw[raw["state_abbr"].isin(STATE_ABBR_TO_FIPS)].copy()
    raw["state_fips"] = raw["state_abbr"].map(STATE_ABBR_TO_FIPS).astype("string")
    raw["state_name"] = raw["state_fips"].map(FIPS_TO_NAME)

    result = raw[["state_fips", "state_name", *FOOD_COLUMNS]].copy()
    _validate_geography(result, path.name)
    for column in FOOD_COLUMNS:
        result[column] = pd.to_numeric(result[column], errors="raise")
        _check_numeric_bounds(result, column, 0, 100)
    if not result["very_low_food_security_pct"].le(result["food_insecurity_pct"]).all():
        raise ValueError("Very low food security cannot exceed total food insecurity")
    return result.sort_values("state_fips").reset_index(drop=True)


def load_gini(path: Path) -> pd.DataFrame:
    """Reshape the one-row wide ACS B19083 Gini table to state-level values."""
    raw = pd.read_csv(path, encoding="utf-8-sig", dtype="string")
    if len(raw) != 1 or str(raw.at[0, "Label (Grouping)"]).strip() != "Gini Index":
        raise ValueError(f"{path.name}: expected one Gini Index data row")

    records = []
    for name, fips in STATE_FIPS.items():
        estimate_col = f"{name}!!Estimate"
        moe_col = f"{name}!!Margin of Error"
        if estimate_col not in raw or moe_col not in raw:
            raise ValueError(f"{path.name}: missing Gini fields for {name}")
        estimate = pd.to_numeric(raw.at[0, estimate_col].strip(), errors="raise")
        moe = pd.to_numeric(raw.at[0, moe_col].replace("±", "").strip(), errors="raise")
        records.append(
            {
                "state_fips": fips,
                "state_name": name,
                "gini_coefficient": estimate,
                "gini_moe": moe,
            }
        )

    result = pd.DataFrame(records)
    _validate_geography(result, path.name)
    _check_numeric_bounds(result, "gini_coefficient", 0, 1)
    _check_numeric_bounds(result, "gini_moe", 0, 1)
    return result.sort_values("state_fips").reset_index(drop=True)


def load_dimension_scores(path: Path, score_column: str) -> pd.DataFrame:
    """Load a previously validated education or healthcare score; don't rescore."""
    raw = pd.read_csv(path, dtype={"state_fips": "string"})
    required = {"state_fips", "state_name", "year", score_column}
    if not required.issubset(raw.columns):
        raise ValueError(
            f"{path.name}: missing fields {sorted(required - set(raw.columns))}"
        )
    result = raw[["state_fips", "state_name", "year", score_column]].copy()
    _validate_geography(result, path.name)
    if not result["year"].eq(YEAR).all():
        raise ValueError(f"{path.name}: expected year {YEAR}")
    result[score_column] = pd.to_numeric(result[score_column], errors="raise")
    _check_numeric_bounds(result, score_column, 0, 100)
    return result


def validate_dls_dataset(df: pd.DataFrame) -> None:
    """Check coverage, year/period, units, and completeness of the final dataset."""
    if list(df.columns) != DLS_COLUMNS:
        raise ValueError("DLS dataset columns differ from the expected schema")
    _validate_geography(df, "DLS dataset")
    if df.isna().any().any():
        raise ValueError("DLS dataset contains missing values")
    if not df["year"].eq(YEAR).all():
        raise ValueError("DLS dataset must use reference year 2024")
    if not df["food_insecurity_period"].eq(FOOD_INSECURITY_PERIOD).all():
        raise ValueError("Incorrect USDA pooled period")
    for column in ("education_score", "healthcare_score", *FOOD_COLUMNS):
        _check_numeric_bounds(df, column, 0, 100)
    for column in ("gini_coefficient", "gini_moe"):
        _check_numeric_bounds(df, column, 0, 1)
    if not df["very_low_food_security_pct"].le(df["food_insecurity_pct"]).all():
        raise ValueError("Very low food security exceeds total food insecurity")


def build_dls_dataset(raw_dir: Path, processed_dir: Path) -> pd.DataFrame:
    """Merge four DLS dimensions with a single canonical state/year key."""
    education = load_dimension_scores(
        processed_dir / "education_metrics_2024.csv", "education_score"
    )
    healthcare = load_dimension_scores(
        processed_dir / "health_metrics_2024.csv", "healthcare_score"
    ).drop(columns="state_name")
    food = load_food_insecurity(raw_dir / "food_insecurity_2022_2024.xlsx").drop(
        columns="state_name"
    )
    gini = load_gini(raw_dir / "gini_2024.csv").drop(columns="state_name")

    result = (
        education.merge(
            healthcare, on=["state_fips", "year"], how="left", validate="one_to_one"
        )
        .merge(food, on="state_fips", how="left", validate="one_to_one")
        .merge(gini, on="state_fips", how="left", validate="one_to_one")
    )
    result["food_insecurity_period"] = FOOD_INSECURITY_PERIOD
    result = result[DLS_COLUMNS].sort_values("state_fips").reset_index(drop=True)
    validate_dls_dataset(result)
    return result


def main() -> None:
    """Run from the repo root: uv run python -m prosperity.preprocessing.dls."""
    root = Path(__file__).resolve().parents[2]
    raw_dir = root / "data/raw/decent-living-standards"
    processed_dir = root / "data/processed"
    result = build_dls_dataset(raw_dir, processed_dir)
    output = processed_dir / "dls_2024.csv"
    output.parent.mkdir(parents=True, exist_ok=True)
    result.to_csv(output, index=False)
    print(f"Saved {len(result)} states × {len(result.columns)} columns to {output}")


if __name__ == "__main__":
    main()
