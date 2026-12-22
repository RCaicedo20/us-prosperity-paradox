"""Tests for the education inputs and 75/25 relative scoring method."""

from pathlib import Path

import pandas as pd
import pytest

from prosperity.preprocessing.education import (
    STATE_FIPS,
    build_education_dataset,
    clean_state_names,
    percent_rank_0_100,
    require_50_states,
    score_education,
)


def test_state_name_cleaning() -> None:
    raw = pd.Series([" New York4 ", " Alabama......  ", "Kentucky\t"])
    assert clean_state_names(raw).tolist() == ["New York", "Alabama", "Kentucky"]


def test_state_validation_rejects_duplicate() -> None:
    codes = list(STATE_FIPS.values())
    codes[-1] = codes[0]
    with pytest.raises(ValueError, match="expected 50 unique"):
        require_50_states(pd.DataFrame({"state_fips": codes}), "test")


def test_percent_rank_matches_r_with_ties() -> None:
    values = pd.Series([10, 20, 20, 30], dtype=float)
    actual = percent_rank_0_100(values)
    expected = [0, 100 / 3, 100 / 3, 100]
    assert actual.to_numpy() == pytest.approx(expected)


def test_scoring_formula_and_directions() -> None:
    # Synthetic test-only values; NOT research observations.
    states = sorted(STATE_FIPS.items(), key=lambda entry: entry[1])
    df = pd.DataFrame(
        {
            "state_name": [name for name, _ in states],
            "state_fips": [code for _, code in states],
            "spending_per_pupil_usd": [10000 + 100 * i for i in range(50)],
            "pupil_teacher_ratio": [22 - 0.1 * i for i in range(50)],
            "naep_math_score": [250 + i for i in range(50)],
            "naep_reading_score": [240 + i for i in range(50)],
        }
    )
    result = score_education(df)
    # All four component ranks point in the same direction in this fixture.
    assert result.loc[0, "education_score"] == pytest.approx(0)
    assert result.loc[49, "education_score"] == pytest.approx(100)
    assert result.loc[49, "education_rank"] == 1
    assert result.loc[49, "staffing_percentile"] == pytest.approx(100)
    assert result["education_score"].to_numpy() == pytest.approx(
        0.75 * result["outcome_score"].to_numpy()
        + 0.25 * result["resource_score"].to_numpy()
    )


def test_original_data_integration_when_available() -> None:
    """Use original raw files locally; skip if excluded from the checkout."""
    pytest.importorskip("xlrd")
    root = Path(__file__).resolve().parents[1]
    folder = root / "data/raw/decent-living-standards/access-to-education"
    required = [
        "school_finances_2024.xlsx",
        "school_staffing_2024.xlsx",
        "naep_math_2024.Xls",
        "naep_reading_2024.Xls",
    ]
    if not all((folder / item).is_file() for item in required):
        pytest.skip("Original education files are not included in Git")

    result = build_education_dataset(folder)
    assert result.shape == (50, 15)
    assert result["state_fips"].nunique() == 50
    assert result.isna().sum().sum() == 0

    ma = result.loc[result["state_name"].eq("Massachusetts")].iloc[0]
    nj = result.loc[result["state_name"].eq("New Jersey")].iloc[0]
    assert ma["education_score"] == pytest.approx(97.95918367)
    assert nj["education_score"] == pytest.approx(94.38775510)
    assert ma["education_rank"] == 1
    assert nj["education_rank"] == 2
