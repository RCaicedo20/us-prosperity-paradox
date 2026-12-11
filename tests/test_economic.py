"""Tests for the economic-prosperity preprocessing pipeline."""

from pathlib import Path

import pandas as pd
import pytest

from prosperity.preprocessing.economic import (
    build_economic_dataset,
    require_50_states,
)


def test_state_coverage_rejects_duplicates() -> None:
    duplicated = pd.DataFrame({"state_fips": ["01"] * 50})
    with pytest.raises(ValueError, match="invalid state coverage|duplicated"):
        require_50_states(duplicated, "test")


def test_state_coverage_rejects_missing_states() -> None:
    incomplete = pd.DataFrame({"state_fips": ["01", "02"]})
    with pytest.raises(ValueError, match="invalid state coverage"):
        require_50_states(incomplete, "test")


def test_economic_pipeline_with_local_raw_data() -> None:
    raw_dir = Path(__file__).resolve().parents[1] / "data/raw/economic-prosperity-data"
    if not raw_dir.is_dir() or not (raw_dir / "SAGDP1.csv").exists():
        pytest.skip("Raw source files are intentionally excluded from the repository")

    df = build_economic_dataset(raw_dir)
    assert df.shape == (50, 10)
    alabama = df.loc[df["state_name"].eq("Alabama")].iloc[0]
    assert alabama["gdp_per_capita_usd"] == pytest.approx(
        (323404.8 * 1_000_000) / 5163055
    )
    assert alabama["median_hourly_wage_usd"] == pytest.approx(21.07)
    assert alabama["median_household_income_usd"] == 66659
    assert alabama["productivity_growth_pct"] == pytest.approx(0.2)
