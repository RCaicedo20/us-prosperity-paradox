"""Build the 2024 US state economic-prosperity dataset from original sources."""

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


def load_bea_metric(path: Path, column_name: str) -> pd.DataFrame:
    """Read a BEA one-year export (SAGDP1 or SAINC1)."""
    df = pd.read_csv(path, skiprows=3, dtype={"GeoFIPS": "string"})
    df = df[df["GeoFIPS"].str.fullmatch(r"\d{5}", na=False)].copy()
    df["state_fips"] = df["GeoFIPS"].str[:2]
    df = df[df["state_fips"].isin(STATE_FIPS)].copy()
    df = df[["state_fips", str(YEAR)]].rename(columns={str(YEAR): column_name})
    df[column_name] = pd.to_numeric(df[column_name], errors="raise")
    if column_name == "population":
        df[column_name] = df[column_name].astype("int64")
    require_50_states(df, path.name)
    return df


def load_wages(path: Path) -> pd.DataFrame:
    """Return May 2024 BLS all-occupations median hourly wages by state."""
    df = pd.read_excel(
        path,
        sheet_name="state_M2024_dl",
        usecols=["AREA", "AREA_TITLE", "AREA_TYPE", "NAICS", "OCC_CODE", "H_MEDIAN"],
        dtype={"AREA": "string", "NAICS": "string", "OCC_CODE": "string"},
    )
    df["AREA"] = df["AREA"].str.zfill(2)
    df["NAICS"] = df["NAICS"].str.zfill(6)
    df = df[
        df["AREA"].isin(STATE_FIPS)
        & df["AREA_TYPE"].eq(2)
        & df["NAICS"].eq("000000")
        & df["OCC_CODE"].eq("00-0000")
    ].copy()
    df = df.rename(
        columns={
            "AREA": "state_fips",
            "AREA_TITLE": "state_name",
            "H_MEDIAN": "median_hourly_wage_usd",
        }
    )[["state_fips", "state_name", "median_hourly_wage_usd"]]
    df["median_hourly_wage_usd"] = pd.to_numeric(
        df["median_hourly_wage_usd"], errors="raise"
    )
    require_50_states(df, path.name)
    return df


def state_name_lookup(wages: pd.DataFrame) -> pd.DataFrame:
    """Produce a single state-name-to-FIPS mapping from BLS wage rows."""
    return wages[["state_name", "state_fips"]].copy()


def load_household_income(path: Path, state_lookup: pd.DataFrame) -> pd.DataFrame:
    """Reshape the wide ACS B19013 export into one row per state."""
    wide = pd.read_csv(path, encoding="utf-8-sig", dtype="string")
    if len(wide) != 1:
        raise ValueError("B19013: expected one row for median household income")

    records = []
    for name in wide.columns:
        if not name.endswith("!!Estimate"):
            continue
        state_name = name.removesuffix("!!Estimate")
        moe_name = f"{state_name}!!Margin of Error"
        if moe_name not in wide:
            raise ValueError(f"B19013: missing margin-of-error field: {moe_name}")
        estimate = wide.at[0, name].replace(",", "")
        moe = wide.at[0, moe_name].replace(",", "").replace("±", "")
        records.append(
            {
                "state_name": state_name,
                "median_household_income_usd": estimate,
                "household_income_moe_usd": moe,
            }
        )

    df = pd.DataFrame(records)
    for column in ("median_household_income_usd", "household_income_moe_usd"):
        df[column] = pd.to_numeric(df[column], errors="raise")
    df = state_lookup.merge(df, on="state_name", how="left", validate="one_to_one")
    require_50_states(df, path.name)
    return df.drop(columns="state_name")


def load_productivity(path: Path, state_lookup: pd.DataFrame) -> pd.DataFrame:
    """Read BLS private-nonfarm labor-productivity growth (2024 vs 2023)."""
    df = pd.read_excel(path, sheet_name="MachineReadable")
    df = df[
        df["Year"].eq(YEAR)
        & df["Sector"].eq("Private nonfarm")
        & df["Basis"].eq("All workers")
        & df["Measure"].eq("Labor productivity")
        & df["Units"].eq("% Change from previous year")
    ].rename(columns={"Area": "state_name", "Value": "productivity_growth_pct"})
    df = state_lookup.merge(
        df[["state_name", "productivity_growth_pct"]],
        on="state_name",
        how="left",
        validate="one_to_one",
    )
    df["productivity_growth_pct"] = pd.to_numeric(
        df["productivity_growth_pct"], errors="raise"
    )
    require_50_states(df, path.name)
    return df.drop(columns="state_name")


def validate_economic_dataset(df: pd.DataFrame) -> None:
    """Check join coverage and basic economic data invariants."""
    require_50_states(df, "economic dataset")
    if df.isna().any().any():
        raise ValueError(f"Missing values:\n{df.isna().sum()[lambda x: x > 0]}")
    if not df["year"].eq(YEAR).all():
        raise ValueError("Unexpected years")
    positive = (
        "gdp_usd",
        "population",
        "gdp_per_capita_usd",
        "median_hourly_wage_usd",
        "median_household_income_usd",
    )
    for column in positive:
        if not df[column].gt(0).all():
            raise ValueError(f"{column} must be positive")
    if not df["household_income_moe_usd"].ge(0).all():
        raise ValueError("Household income margins of error must not be negative")


def build_economic_dataset(raw_dir: Path) -> pd.DataFrame:
    """Transform and join the five sources without modifying raw files."""
    gdp = load_bea_metric(raw_dir / "SAGDP1.csv", "gdp_million_usd")
    population = load_bea_metric(raw_dir / "SAINC1.csv", "population")
    wages = load_wages(raw_dir / "BLS Occupational employment and wage statistics.xlsx")
    lookup = state_name_lookup(wages)
    income = load_household_income(raw_dir / "B19013.csv", lookup)
    productivity = load_productivity(
        raw_dir / "labor-productivity-by-state-and-region.xlsx", lookup
    )

    df = (
        wages.merge(gdp, on="state_fips", how="left", validate="one_to_one")
        .merge(population, on="state_fips", how="left", validate="one_to_one")
        .merge(income, on="state_fips", how="left", validate="one_to_one")
        .merge(productivity, on="state_fips", how="left", validate="one_to_one")
    )
    df["gdp_usd"] = df["gdp_million_usd"] * 1_000_000
    df["gdp_per_capita_usd"] = df["gdp_usd"] / df["population"]
    df["year"] = YEAR
    df = (
        df[
            [
                "state_fips",
                "state_name",
                "year",
                "gdp_usd",
                "population",
                "gdp_per_capita_usd",
                "median_hourly_wage_usd",
                "median_household_income_usd",
                "household_income_moe_usd",
                "productivity_growth_pct",
            ]
        ]
        .sort_values("state_fips")
        .reset_index(drop=True)
    )
    validate_economic_dataset(df)
    return df


def main() -> None:
    """Build the local processed CSV: python -m prosperity.preprocessing.economic."""
    project_root = Path(__file__).resolve().parents[2]
    raw_dir = project_root / "data/raw/economic-prosperity-data"
    output = project_root / "data/processed/economic_prosperity_2024.csv"
    df = build_economic_dataset(raw_dir)
    output.parent.mkdir(parents=True, exist_ok=True)
    df.to_csv(output, index=False)
    print(f"Saved {len(df)} states to {output}")


if __name__ == "__main__":
    main()
