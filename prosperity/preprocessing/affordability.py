"""Build the 2024 US state affordability dataset from original sources."""

from pathlib import Path

import pandas as pd

YEAR = 2024
STATE_FIPS = frozenset(
    [
        "01",
        "02",
        "04",
        "05",
        "06",
        "08",
        "09",
        "10",
        "12",
        "13",
        "15",
        "16",
        "17",
        "18",
        "19",
        "20",
        "21",
        "22",
        "23",
        "24",
        "25",
        "26",
        "27",
        "28",
        "29",
        "30",
        "31",
        "32",
        "33",
        "34",
        "35",
        "36",
        "37",
        "38",
        "39",
        "40",
        "41",
        "42",
        "44",
        "45",
        "46",
        "47",
        "48",
        "49",
        "50",
        "51",
        "53",
        "54",
        "55",
        "56",
    ]
)


def require_50_states(df: pd.DataFrame, source: str) -> None:
    """Reject missing, duplicated, or unexpected state FIPS values."""
    codes = df["state_fips"].tolist()
    if len(codes) != 50 or set(codes) != STATE_FIPS:
        missing = sorted(STATE_FIPS - set(codes))
        extra = sorted(set(codes) - STATE_FIPS)
        raise ValueError(
            f"{source}: invalid state coverage; missing={missing}, extra={extra}"
        )
    if df["state_fips"].duplicated().any():
        raise ValueError(f"{source}: duplicated state FIPS codes")


def state_name_lookup(rpp: pd.DataFrame) -> pd.DataFrame:
    """Produce a single state-name-to-FIPS mapping from rpp rows"""
    return rpp[["state_name", "state_fips"]].copy()


def load_rpp(path: Path, column_name: str) -> pd.DataFrame:
    """Read a BEA one-year export (Add state_fips and state_name)"""
    df = pd.read_csv(path, skiprows=3, dtype={"GeoFIPS": "string"})
    df = df[df["GeoFIPS"].str.fullmatch(r"\d{5}", na=False)].copy()
    df["state_fips"] = df["GeoFIPS"].str[:2]
    df = df[df["state_fips"].isin(STATE_FIPS)].copy()
    df = df[["state_fips", "GeoName", "2024"]].rename(
        columns={"GeoName": "state_name", "2024": column_name}
    )
    df[column_name] = pd.to_numeric(df[column_name], errors="raise")
    require_50_states(df, path.name)
    return df


def load_rb(path: Path) -> pd.DataFrame:
    """Read raw rent burden and then calculate state-level renter housing cost burden"""
    raw = pd.read_csv(path)
    raw["category"] = (
        raw["Label (Grouping)"].str.replace("\u00a0", " ", regex=False).str.strip()
    )
    categories = {
        "Total:": "total",
        "30.0 to 34.9 percent": "burden_30_34",
        "35.0 to 39.9 percent": "burden_35_39",
        "40.0 to 49.9 percent": "burden_40_49",
        "50.0 percent or more": "burden_50_plus",
        "Not computed": "not_computed",
    }
    estimate_columns = raw.columns[raw.columns.str.endswith("!!Estimate")]
    counts = (
        raw.set_index("category")
        .loc[list(categories), estimate_columns]
        .T.rename(columns=categories)
    )
    counts.index = counts.index.str.removesuffix("!!Estimate")
    counts.index.name = "state_name"
    counts = counts.reset_index()
    count_columns = list(categories.values())
    counts[count_columns] = counts[count_columns].apply(
        lambda col: pd.to_numeric(
            col.str.replace(",", "", regex=False),
            errors="raise",
        )
    )
    counts = counts.loc[
        ~counts["state_name"].isin(
            [
                "District of Columbia",
                "Puerto Rico",
            ]
        )
    ].copy()
    if len(counts) != 50 or not counts["state_name"].is_unique:
        raise ValueError("Expected 50 unique US states")
    computable = counts["total"] - counts["not_computed"]
    burdened = counts[
        [
            "burden_30_34",
            "burden_35_39",
            "burden_40_49",
            "burden_50_plus",
        ]
    ].sum(axis=1)
    if (computable <= 0).any() or (burdened > computable).any():
        raise ValueError("Invalid rent-burden counts")
    counts["rent_burden_pct"] = 100 * burdened / computable
    counts["severe_rent_burden_pct"] = 100 * counts["burden_50_plus"] / computable
    return counts[
        [
            "state_name",
            "rent_burden_pct",
            "severe_rent_burden_pct",
        ]
    ].reset_index(drop=True)


def load_mgr(path: Path, state_lookup: pd.DataFrame) -> pd.DataFrame:
    mgr_raw = pd.read_csv(path, encoding="utf-8-sig", dtype="string")
    if len(mgr_raw) != 1:
        raise ValueError("Expected one row")
    records = []
    for column in mgr_raw.columns:
        if not column.endswith("!!Estimate"):
            continue
        state = column.removesuffix("!!Estimate")
        moe_column = f"{state}!!Margin of Error"
        estimate = str(mgr_raw.at[0, column])
        moe = str(mgr_raw.at[0, moe_column])
        records.append(
            {
                "state_name": state,
                "median_gross_rent_usd": int(estimate.replace(",", "")),
                "gross_rent_moe_usd": int(moe.replace("±", "").replace(",", "")),
            }
        )
    rent = pd.DataFrame(records)
    rent = rent[rent["state_name"].isin(state_lookup["state_name"])].copy()
    return rent


def load_mri(path: Path, state_loolup: pd.DataFrame) -> pd.DataFrame:
    """Read raw data and clean the dataset"""
    mri_raw = pd.read_csv(
        path, encoding="utf-8-sig", dtype="string", skiprows=[1, 2, 3]
    )
    if len(mri_raw) != 1:
        raise ValueError("Expected one row")
    records = []
    for column in mri_raw.columns:
        if not column.endswith("!!Estimate"):
            continue
        state = column.removesuffix("!!Estimate")
        moe_column = f"{state}!!Margin of Error"
        estimate = str(mri_raw.at[0, column])
        moe = str(mri_raw.at[0, moe_column])
        records.append(
            {
                "state_name": state,
                "median_renter_income_usd": int(estimate.replace(",", "")),
                "renter_income_moe_usd": int(moe.replace("±", "").replace(",", "")),
            }
        )
    renter_income = pd.DataFrame(records)
    renter_income = renter_income[
        renter_income["state_name"].isin(state_loolup["state_name"])
    ].copy()
    return renter_income


def validate_affordability_dataset(df: pd.DataFrame) -> None:
    """Check join coverage and basic economic data invariants."""
    require_50_states(df, "affordability dataset")
    if df.isna().any().any():
        raise ValueError(f"Missing values:\n{df.isna().sum()[lambda x: x > 0]}")
    if not df["year"].eq(YEAR).all():
        raise ValueError("Unexpected years")
    positive = (
        "regional_price_parity",
        "median_gross_rent_usd",
        "median_renter_income_usd",
        "rent_burden_pct",
        "severe_rent_burden_pct",
    )
    for column in positive:
        if not df[column].gt(0).all():
            raise ValueError(f"{column} must be positive")
    if (
        not df["gross_rent_moe_usd"].ge(0).all()
        or not df["renter_income_moe_usd"].ge(0).all()
    ):
        raise ValueError("Margins of error must not be negative")
    assert df["rent_burden_pct"].between(0, 100).all()
    assert df["severe_rent_burden_pct"].between(0, 100).all()
    assert (df["severe_rent_burden_pct"] <= df["rent_burden_pct"]).all()


def build_affordability_dataset(raw_dir: Path) -> pd.DataFrame:
    """Transform adn join the four sources without modifying raw files."""
    rpp = load_rpp(raw_dir / "SARPP.csv", "regional_price_parity")
    lookup = state_name_lookup(rpp)
    rb = load_rb(raw_dir / "B25070.csv")
    mgr = load_mgr(raw_dir / "B25064.csv", lookup)
    mri = load_mri(raw_dir / "B25119.csv", lookup)

    df = (
        rpp.merge(rb, on="state_name", how="left", validate="one_to_one")
        .merge(mgr, on="state_name", how="left", validate="one_to_one")
        .merge(mri, on="state_name", how="left", validate="one_to_one")
    )
    df["year"] = YEAR
    df = (
        df[
            [
                "state_fips",
                "state_name",
                "year",
                "regional_price_parity",
                "median_gross_rent_usd",
                "gross_rent_moe_usd",
                "median_renter_income_usd",
                "renter_income_moe_usd",
                "rent_burden_pct",
                "severe_rent_burden_pct",
            ]
        ]
        .sort_values("state_fips")
        .reset_index(drop=True)
    )
    validate_affordability_dataset(df)
    return df


def main() -> None:
    """Build the lcoal processed CSV: python -m prosperity.preprocessing.affordability."""
    project_root = Path(__file__).resolve().parents[2]
    raw_dir = project_root / "data/raw/affordability-data"
    output = project_root / "data/processed/affordability_2024.csv"
    df = build_affordability_dataset(raw_dir)
    output.parent.mkdir(parents=True, exist_ok=True)
    df.to_csv(output, index=False)
    print(f"Saved {len(df)} states to {output}")


if __name__ == "__main__":
    main()
