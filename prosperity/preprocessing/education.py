"""Reproducible 2024-centered state education metrics and 75/25 score.

Sources
-------
- Census school finance, Table 8 (FY2024): current spending per pupil
- NCES CCD Table 2 (SY2023-24): pupil/teacher ratio
- NAEP 2024, Grade 8, all students: mathematics and reading mean scale scores

Scores are RELATIVE 0-100 percentile ranks among the 50 US states, not
percentages of a scientifically established decent-living standard.
"""

from pathlib import Path

import pandas as pd

YEAR = 2024

# Canonical state lookup, independent of other already-processed datasets.
# Once the DLS pipeline is complete, this mapping can move to a shared module.
STATE_FIPS = {
    "Alabama": "01",
    "Alaska": "02",
    "Arizona": "04",
    "Arkansas": "05",
    "California": "06",
    "Colorado": "08",
    "Connecticut": "09",
    "Delaware": "10",
    "Florida": "12",
    "Georgia": "13",
    "Hawaii": "15",
    "Idaho": "16",
    "Illinois": "17",
    "Indiana": "18",
    "Iowa": "19",
    "Kansas": "20",
    "Kentucky": "21",
    "Louisiana": "22",
    "Maine": "23",
    "Maryland": "24",
    "Massachusetts": "25",
    "Michigan": "26",
    "Minnesota": "27",
    "Mississippi": "28",
    "Missouri": "29",
    "Montana": "30",
    "Nebraska": "31",
    "Nevada": "32",
    "New Hampshire": "33",
    "New Jersey": "34",
    "New Mexico": "35",
    "New York": "36",
    "North Carolina": "37",
    "North Dakota": "38",
    "Ohio": "39",
    "Oklahoma": "40",
    "Oregon": "41",
    "Pennsylvania": "42",
    "Rhode Island": "44",
    "South Carolina": "45",
    "South Dakota": "46",
    "Tennessee": "47",
    "Texas": "48",
    "Utah": "49",
    "Vermont": "50",
    "Virginia": "51",
    "Washington": "53",
    "West Virginia": "54",
    "Wisconsin": "55",
    "Wyoming": "56",
}


def clean_state_names(values: pd.Series) -> pd.Series:
    """Normalize source decoration (dotted leaders, footnotes, whitespace)."""
    return (
        values.astype("string")
        .str.replace("\u00a0", " ", regex=False)
        .str.strip()
        .str.replace(r"\.+$", "", regex=True)
        .str.replace(r"\d+$", "", regex=True)
        .str.strip()
    )


def require_50_states(df: pd.DataFrame, source: str) -> None:
    """Reject dropped/duplicated state rows before scoring or merging."""
    codes = df["state_fips"].tolist()
    actual = set(codes)
    expected = set(STATE_FIPS.values())
    if len(codes) != 50 or actual != expected or df["state_fips"].duplicated().any():
        raise ValueError(
            f"{source}: expected 50 unique US states; "
            f"missing={sorted(expected - actual)}, "
            f"extra={sorted(actual - expected)}"
        )
    if "state_name" in df.columns and df["state_name"].duplicated().any():
        raise ValueError(f"{source}: duplicate state names")


def _standardize_states(
    df: pd.DataFrame, value_column: str, source: str
) -> pd.DataFrame:
    """Assign canonical FIPS, filter aggregates, and validate a source metric."""
    df = df.copy()
    df["state_name"] = clean_state_names(df["state_name"])
    df = df[df["state_name"].isin(STATE_FIPS)].copy()
    df["state_fips"] = df["state_name"].map(STATE_FIPS).astype("string")
    df[value_column] = pd.to_numeric(df[value_column], errors="raise")
    if df[value_column].isna().any():
        raise ValueError(f"{source}: missing {value_column} values")
    df = df[["state_fips", "state_name", value_column]]
    require_50_states(df, source)
    return df


def load_school_spending(path: Path) -> pd.DataFrame:
    """Census FY2024, Table 8: nominal current dollars per pupil."""
    raw = pd.read_excel(
        path,
        sheet_name="8",
        header=None,
        usecols="A,C",
        names=["state_name", "spending_per_pupil_usd"],
    )
    df = _standardize_states(raw, "spending_per_pupil_usd", path.name)
    if not df["spending_per_pupil_usd"].gt(0).all():
        raise ValueError("School spending must be positive")
    return df


def load_school_staffing(path: Path) -> pd.DataFrame:
    """NCES CCD SY2023-24, Table 2: pupils per full-time-equivalent teacher."""
    raw = pd.read_excel(
        path,
        sheet_name="Table 2 Sch Dist Memb FTE",
        header=None,
        skiprows=2,
        usecols="A,H",
        names=["state_name", "pupil_teacher_ratio"],
    )
    df = _standardize_states(raw, "pupil_teacher_ratio", path.name)
    if not df["pupil_teacher_ratio"].gt(0).all():
        raise ValueError("Pupil/teacher ratio must be positive")
    return df


def load_naep(path: Path, column_name: str) -> pd.DataFrame:
    """NAEP 2024 Grade 8, all-student mean score, from DATATABLE worksheet.

    Original .Xls files require the ``xlrd`` dependency in the uv environment.
    """
    raw = pd.read_excel(
        path,
        sheet_name="DATATABLE",
        header=8,
        usecols="A:D",
    )
    required = {"Year", "Jurisdiction", "All students", "Average scale score"}
    if not required.issubset(raw.columns):
        raise ValueError(f"{path.name}: unexpected NAEP header: {list(raw.columns)}")
    filtered = raw.loc[
        pd.to_numeric(raw["Year"], errors="coerce").eq(YEAR)
        & raw["All students"].eq("All students"),
        ["Jurisdiction", "Average scale score"],
    ].rename(columns={"Jurisdiction": "state_name", "Average scale score": column_name})
    df = _standardize_states(filtered, column_name, path.name)
    if not df[column_name].between(0, 500).all():
        raise ValueError(f"{column_name} outside the NAEP 0–500 scale")
    return df


def build_education_inputs(raw_dir: Path) -> pd.DataFrame:
    """Join four original indicators without calculating any composite score."""
    spending = load_school_spending(raw_dir / "school_finances_2024.xlsx")
    staffing = load_school_staffing(raw_dir / "school_staffing_2024.xlsx")
    math = load_naep(raw_dir / "naep_math_2024.Xls", "naep_math_score")
    reading = load_naep(raw_dir / "naep_reading_2024.Xls", "naep_reading_score")

    df = spending
    for other in (staffing, math, reading):
        df = df.merge(
            other.drop(columns="state_name"),
            on="state_fips",
            how="left",
            validate="one_to_one",
        )
    require_50_states(df, "education inputs")
    if df.isna().any().any():
        raise ValueError(
            f"Education input values are missing: {df.isna().sum().to_dict()}"
        )
    return df.sort_values("state_fips").reset_index(drop=True)


def percent_rank_0_100(values: pd.Series) -> pd.Series:
    """Match dplyr::percent_rank(): (min_rank(x)-1)/(n-1)*100, ties=min."""
    if len(values) < 2 or values.isna().any():
        raise ValueError("Percentile ranking requires >=2 nonmissing observations")
    return 100 * (values.rank(method="min") - 1) / (len(values) - 1)


def score_education(inputs: pd.DataFrame) -> pd.DataFrame:
    """Apply the selected 75% outcomes / 25% resources relative index."""
    df = inputs.copy()
    require_50_states(df, "education scoring input")
    cols = [
        "spending_per_pupil_usd",
        "pupil_teacher_ratio",
        "naep_math_score",
        "naep_reading_score",
    ]
    if df[cols].isna().any().any():
        raise ValueError("Cannot score incomplete education data")
    if not df[["spending_per_pupil_usd", "pupil_teacher_ratio"]].gt(0).all().all():
        raise ValueError("Resources must be positive")
    if (
        not df[["naep_math_score", "naep_reading_score"]]
        .apply(lambda col: col.between(0, 500).all())
        .all()
    ):
        raise ValueError("NAEP scores must lie on the 0–500 scale")

    df["math_percentile"] = percent_rank_0_100(df["naep_math_score"])
    df["reading_percentile"] = percent_rank_0_100(df["naep_reading_score"])
    df["spending_percentile"] = percent_rank_0_100(df["spending_per_pupil_usd"])
    df["staffing_percentile"] = percent_rank_0_100(-df["pupil_teacher_ratio"])

    df["outcome_score"] = (df["math_percentile"] + df["reading_percentile"]) / 2
    df["resource_score"] = (df["spending_percentile"] + df["staffing_percentile"]) / 2
    df["education_score"] = 0.75 * df["outcome_score"] + 0.25 * df["resource_score"]
    df["education_rank"] = (
        df["education_score"].rank(method="min", ascending=False).astype(int)
    )
    df.insert(2, "year", YEAR)
    if not df["education_score"].between(0, 100).all():
        raise ValueError("Education scores must be between 0 and 100")
    return df.sort_values("state_fips").reset_index(drop=True)


def build_education_dataset(raw_dir: Path) -> pd.DataFrame:
    """Rebuild all education indicators and the research-defined score."""
    return score_education(build_education_inputs(raw_dir))


def main() -> None:
    """Run from the repo root: uv run python -m prosperity.preprocessing.education"""
    root = Path(__file__).resolve().parents[2]
    raw_dir = root / "data/raw/decent-living-standards/access-to-education"
    output = root / "data/processed/education_metrics_2024.csv"
    df = build_education_dataset(raw_dir)
    output.parent.mkdir(parents=True, exist_ok=True)
    df.to_csv(output, index=False)
    print(f"Saved {df.shape[0]} states to {output}")
    print(
        df.nsmallest(5, "education_rank")[["state_name", "education_score"]].to_string(
            index=False
        )
    )


if __name__ == "__main__":
    main()
