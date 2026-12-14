"""Tests for the 2024 affordability preprocessing pipeline."""

from pathlib import Path

import pandas as pd
import pytest

from prosperity.preprocessing.affordability import (
    STATE_FIPS,
    build_affordability_dataset,
    load_rb,
    load_rpp,
    require_50_states,
)


@pytest.fixture
def rent_burden_csv(tmp_path: Path) -> Path:
    """Make a small synthetic ACS-shaped file to test the rent-burden formula."""
    # This is test-only data, not economic research data.
    counts = {
        "Total:": 1000,
        "30.0 to 34.9 percent": 100,
        "35.0 to 39.9 percent": 50,
        "40.0 to 49.9 percent": 50,
        "50.0 percent or more": 100,
        "Not computed": 100,
    }

    records = [
        {"Label (Grouping)": label} for label in counts
    ]
    df = pd.DataFrame(records)

    for index in range(50):
        state = "Alabama" if index == 0 else f"Test State {index:02}"
        df[f"{state}!!Estimate"] = [f"{v:,}" for v in counts.values()]

    # The source contains DC and Puerto Rico, but the result must not.
    df["District of Columbia!!Estimate"] = [f"{v:,}" for v in counts.values()]
    df["Puerto Rico!!Estimate"] = [f"{v:,}" for v in counts.values()]

    path = tmp_path / "B25070.csv"
    df.to_csv(path, index=False)
    return path


def test_require_50_states_rejects_duplicate() -> None:
    codes = sorted(STATE_FIPS)
    codes[-1] = codes[0]  # Duplicate one state and omit another.

    with pytest.raises(ValueError, match="invalid state coverage"):
        require_50_states(pd.DataFrame({"state_fips": codes}), "test")


def test_rpp_preserves_original_price_index(tmp_path: Path) -> None:
    """An RPP of 88.823 must not become 88,823,000."""
    path = tmp_path / "SARPP.csv"
    lines = [
        "BEA metadata",
        "Regional price parities (all items)",
        "State or DC",
        "GeoFIPS,GeoName,2024",
    ]
    for i, fips in enumerate(sorted(STATE_FIPS)):
        value = "88.823" if i == 0 else "100.000"
        lines.append(f"{fips}000,Test State {i:02},{value}")
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")

    result = load_rpp(path, "regional_price_parity")

    assert len(result) == 50
    assert result.loc[0, "regional_price_parity"] == pytest.approx(88.823)
    assert result["regional_price_parity"].between(80, 120).all()


def test_rent_burden_formula_and_exclusions(rent_burden_csv: Path) -> None:
    result = load_rb(rent_burden_csv)

    # (100 + 50 + 50 + 100) / (1000 - 100) * 100
    expected_burden = 100 * 300 / 900
    expected_severe = 100 * 100 / 900

    assert len(result) == 50
    assert "District of Columbia" not in result["state_name"].values
    assert "Puerto Rico" not in result["state_name"].values
    assert result["rent_burden_pct"].eq(expected_burden).all()
    assert result["severe_rent_burden_pct"].eq(expected_severe).all()


def test_rent_burden_rejects_zero_denominator(rent_burden_csv: Path) -> None:
    raw = pd.read_csv(rent_burden_csv)
    # Make the denominator zero in every area.
    raw.loc[raw["Label (Grouping)"].eq("Not computed"), raw.columns[1:]] = "1,000"
    raw.to_csv(rent_burden_csv, index=False)

    with pytest.raises(ValueError, match="Invalid rent-burden counts"):
        load_rb(rent_burden_csv)


def test_pipeline_against_original_2024_files() -> None:
    """Integration test: skipped when raw files aren't present (e.g. CI)."""
    root = Path(__file__).resolve().parents[1]
    raw_dir = root / "data" / "raw" / "affordability-data"
    required = ("SARPP.csv", "B25070.csv", "B25064.csv", "B25119.csv")

    if not all((raw_dir / name).is_file() for name in required):
        pytest.skip("Original datasets are not available in this environment")

    result = build_affordability_dataset(raw_dir)

    assert result.shape == (50, 10)
    assert result["state_fips"].is_unique
    assert not result.isna().any().any()
    assert result["year"].eq(2024).all()
    assert result["regional_price_parity"].between(80, 120).all()
    assert result["rent_burden_pct"].between(0, 100).all()
    assert result["severe_rent_burden_pct"].le(result["rent_burden_pct"]).all()

    alabama = result.loc[result["state_name"].eq("Alabama")].iloc[0]
    assert alabama["regional_price_parity"] == pytest.approx(88.823)
    assert alabama["median_gross_rent_usd"] == 1077
    assert alabama["median_renter_income_usd"] == 41737
    assert alabama["rent_burden_pct"] == pytest.approx(48.184833, abs=1e-5)
    assert alabama["severe_rent_burden_pct"] == pytest.approx(24.443340, abs=1e-5)