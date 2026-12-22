"""Tests for the 2024-centered DLS data integration pipeline."""

from pathlib import Path

import pandas as pd
import pytest

from prosperity.preprocessing import dls
from prosperity.preprocessing.education import STATE_FIPS


def _fake_food_workbook() -> pd.DataFrame:
    """USDA-shaped table used only for unit tests (not research)."""
    records = []
    for i, abbr in enumerate(dls.STATE_ABBR_TO_FIPS):
        records.append([abbr, 8.0 + i / 10, 0.4, 3.0, 0.2])
    records.extend([["U.S.", 13.3, 0.4, 5.2, 0.2], ["DC", 10.2, 1.5, 4.9, 1.1]])
    return pd.DataFrame(records)


def _fake_gini_csv(path: Path) -> None:
    row = {"Label (Grouping)": "Gini Index"}
    for name in STATE_FIPS:
        row[f"{name}!!Estimate"] = "0.4500"
        row[f"{name}!!Margin of Error"] = "±0.0050"
    row["District of Columbia!!Estimate"] = "0.5100"
    row["District of Columbia!!Margin of Error"] = "±0.0070"
    pd.DataFrame([row]).to_csv(path, index=False)


def _fake_score_csv(path: Path, column: str, score: float) -> None:
    rows = [
        {"state_fips": fips, "state_name": name, "year": 2024, column: score + i / 10}
        for i, (name, fips) in enumerate(STATE_FIPS.items())
    ]
    # Reverse the rows to verify alignment by FIPS rather than row order.
    pd.DataFrame(rows[::-1]).to_csv(path, index=False)


def test_food_loader_maps_abbreviations_and_excludes_aggregates(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    monkeypatch.setattr(pd, "read_excel", lambda *args, **kwargs: _fake_food_workbook())
    result = dls.load_food_insecurity(Path("food_insecurity_2022_2024.xlsx"))

    assert result.shape == (50, 6)
    alabama = result.loc[result["state_fips"].eq("01")].iloc[0]
    assert alabama["state_name"] == "Alabama"
    assert alabama["food_insecurity_pct"] == pytest.approx(8.0)
    assert alabama["very_low_food_security_pct"] == pytest.approx(3.0)
    assert "District of Columbia" not in result["state_name"].values


def test_food_loader_rejects_duplicate_state(monkeypatch: pytest.MonkeyPatch) -> None:
    fake = _fake_food_workbook()
    fake = pd.concat([fake, fake.iloc[[0]]], ignore_index=True)
    monkeypatch.setattr(pd, "read_excel", lambda *args, **kwargs: fake)
    with pytest.raises(ValueError, match="expected 50 unique US states"):
        dls.load_food_insecurity(Path("food_insecurity_2022_2024.xlsx"))


def test_food_loader_rejects_subcategory_above_total(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    fake = _fake_food_workbook()
    fake.loc[0, 3] = 90.0  # Very low food security > total food insecurity.
    monkeypatch.setattr(pd, "read_excel", lambda *args, **kwargs: fake)
    with pytest.raises(ValueError, match="cannot exceed"):
        dls.load_food_insecurity(Path("food_insecurity_2022_2024.xlsx"))


def test_gini_loader_parses_acs_values_and_margins(tmp_path: Path) -> None:
    path = tmp_path / "gini_2024.csv"
    _fake_gini_csv(path)
    result = dls.load_gini(path)

    assert result.shape == (50, 4)
    alabama = result.loc[result["state_fips"].eq("01")].iloc[0]
    assert alabama["gini_coefficient"] == pytest.approx(0.45)
    assert alabama["gini_moe"] == pytest.approx(0.005)


def test_gini_loader_rejects_missing_state_columns(tmp_path: Path) -> None:
    path = tmp_path / "gini_2024.csv"
    _fake_gini_csv(path)
    raw = pd.read_csv(path)
    raw = raw.drop(columns="New York!!Estimate")
    raw.to_csv(path, index=False)

    with pytest.raises(ValueError, match="missing Gini fields for New York"):
        dls.load_gini(path)


def test_dimension_loader_rejects_mismatched_names(tmp_path: Path) -> None:
    path = tmp_path / "education_metrics_2024.csv"
    _fake_score_csv(path, "education_score", 75.0)
    raw = pd.read_csv(path, dtype={"state_fips": "string"})
    raw.loc[raw["state_fips"].eq("01"), "state_name"] = "TEMP"
    raw.loc[raw["state_fips"].eq("02"), "state_name"] = "Alabama"
    raw.loc[raw["state_fips"].eq("01"), "state_name"] = "Alaska"
    raw.to_csv(path, index=False)

    with pytest.raises(ValueError, match="state names do not match FIPS"):
        dls.load_dimension_scores(path, "education_score")


def test_build_dls_joins_by_state_fips(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    processed_dir = tmp_path / "processed"
    processed_dir.mkdir()
    _fake_score_csv(
        processed_dir / "education_metrics_2024.csv", "education_score", 75.0
    )
    _fake_score_csv(processed_dir / "health_metrics_2024.csv", "healthcare_score", 60.0)
    monkeypatch.setattr(pd, "read_excel", lambda *args, **kwargs: _fake_food_workbook())
    _fake_gini_csv(tmp_path / "gini_2024.csv")

    result = dls.build_dls_dataset(tmp_path, processed_dir)

    assert result.shape == (50, 12)
    assert not result.isna().any().any()
    assert result["state_fips"].is_unique
    assert result["food_insecurity_period"].eq("2022-2024").all()
    assert result.loc[0, "state_name"] == "Alabama"
    assert result.loc[0, "education_score"] == 75.0
    assert result.loc[0, "healthcare_score"] == 60.0
    assert result.loc[0, "food_insecurity_pct"] == pytest.approx(8.0)


def test_validate_dls_rejects_bad_period(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    processed_dir = tmp_path / "processed"
    processed_dir.mkdir()
    _fake_score_csv(
        processed_dir / "education_metrics_2024.csv", "education_score", 75.0
    )
    _fake_score_csv(processed_dir / "health_metrics_2024.csv", "healthcare_score", 60.0)
    monkeypatch.setattr(pd, "read_excel", lambda *args, **kwargs: _fake_food_workbook())
    _fake_gini_csv(tmp_path / "gini_2024.csv")
    result = dls.build_dls_dataset(tmp_path, processed_dir)
    result.loc[result["state_fips"].eq("01"), "food_insecurity_period"] = "2024"

    with pytest.raises(ValueError, match="Incorrect USDA pooled period"):
        dls.validate_dls_dataset(result)


def test_integration_with_local_original_sources() -> None:
    """Run against source files when present; skip in clean CI checkouts."""
    root = Path(__file__).resolve().parents[1]
    raw_dir = root / "data/raw/decent-living-standards"
    processed_dir = root / "data/processed"
    inputs = [
        raw_dir / "food_insecurity_2022_2024.xlsx",
        raw_dir / "gini_2024.csv",
        processed_dir / "education_metrics_2024.csv",
        processed_dir / "health_metrics_2024.csv",
    ]
    if not all(path.is_file() for path in inputs):
        pytest.skip("Full raw and processed source files aren't present")

    result = dls.build_dls_dataset(raw_dir, processed_dir)
    assert result.shape == (50, 12)
    alabama = result.loc[result["state_name"].eq("Alabama")].iloc[0]
    texas = result.loc[result["state_name"].eq("Texas")].iloc[0]
    new_york = result.loc[result["state_name"].eq("New York")].iloc[0]
    assert alabama["food_insecurity_pct"] == pytest.approx(12.0915237430)
    assert texas["food_insecurity_pct"] == pytest.approx(17.5510897471)
    assert new_york["gini_coefficient"] == pytest.approx(0.5186)
    assert alabama["education_score"] == pytest.approx(10.4591836735)
    assert alabama["healthcare_score"] == pytest.approx(32.1428571429)
