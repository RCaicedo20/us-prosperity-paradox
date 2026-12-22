"""Unit and integration tests for the 2024 healthcare preprocessing pipeline."""

from pathlib import Path

import pandas as pd
import pytest

from prosperity.preprocessing.education import STATE_FIPS
from prosperity.preprocessing.health import (
    build_healthcare_dataset,
    build_healthcare_inputs,
    parse_insurance_cost_table,
    score_healthcare,
    validate_healthcare_inputs,
)


def _sample_inputs() -> pd.DataFrame:
    """Independent, synthetic state-level input fixture (not research data)."""
    rows = []
    for i, (state_name, fips) in enumerate(STATE_FIPS.items()):
        rows.append(
            {
                "state_fips": fips,
                "state_name": state_name,
                "year": 2024,
                "uninsured_rate_pct": float(i + 1),
                "uninsured_moe_pp": 0.2,
                "insurance_cost_single_pct": float(i + 1),
                "insurance_cost_family_pct": float(i + 1),
            }
        )
    return pd.DataFrame(rows)


def test_score_rewards_lower_uninsured_and_cost_burden() -> None:
    data = _sample_inputs()
    scored = score_healthcare(data)
    best = scored.loc[scored["state_name"].eq("Alabama")].iloc[0]
    worst = scored.loc[scored["state_name"].eq("Wyoming")].iloc[0]
    assert best["healthcare_score"] == pytest.approx(100)
    assert worst["healthcare_score"] == pytest.approx(0)
    assert best["healthcare_rank"] == 1
    assert worst["healthcare_rank"] == 50
    assert (scored["healthcare_score"].between(0, 100)).all()


def test_score_matches_r_percent_rank_ties() -> None:
    data = _sample_inputs()
    # The first two states have exactly identical values in all three metrics.
    data.loc[
        1,
        [
            "uninsured_rate_pct",
            "insurance_cost_single_pct",
            "insurance_cost_family_pct",
        ],
    ] = 1.0
    scored = score_healthcare(data)
    first = scored.loc[scored["state_name"].eq("Alabama")].iloc[0]
    second = scored.loc[scored["state_name"].eq("Alaska")].iloc[0]
    # dplyr percent_rank(-x) uses min_rank; a tie for best has rank 49/50.
    assert first["coverage_score"] == pytest.approx(100 * 48 / 49)
    assert second["coverage_score"] == pytest.approx(100 * 48 / 49)
    assert first["healthcare_score"] == pytest.approx(second["healthcare_score"])
    assert first["healthcare_rank"] == second["healthcare_rank"] == 1


def test_score_weights_components_exactly() -> None:
    scored = score_healthcare(_sample_inputs())
    expected = (
        0.50 * scored["coverage_score"]
        + 0.25 * scored["single_affordability_score"]
        + 0.25 * scored["family_affordability_score"]
    )
    pd.testing.assert_series_equal(
        scored["healthcare_score"], expected, check_names=False
    )


def test_rejects_missing_or_invalid_values() -> None:
    data = _sample_inputs()
    data.loc[0, "insurance_cost_family_pct"] = -1
    with pytest.raises(ValueError, match="insurance_cost_family_pct"):
        validate_healthcare_inputs(data)

    data = _sample_inputs()
    data.loc[0, "uninsured_rate_pct"] = None
    with pytest.raises(ValueError, match="Missing healthcare"):
        score_healthcare(data)


def test_parse_pdf_table_selects_ninth_value() -> None:
    # The synthetic text mimics the official 9-column PDF layout and uses
    # deliberately different year values to verify correct column selection.
    header = "APPENDIX TABLE 1A\n2020 2023 2024 2020 2023 2024 2020 2023 2024\n"
    rows = [f"{name} 2.0 3.0 4.0 1.0 2.0 5.0 3.0 5.0 9.0" for name in STATE_FIPS]
    parsed = parse_insurance_cost_table(
        header + "\n".join(rows),
        appendix="1A",
        value_column="insurance_cost_single_pct",
    )
    assert parsed.shape == (50, 2)
    assert parsed["insurance_cost_single_pct"].eq(9.0).all()


def test_parse_pdf_rejects_wrong_table() -> None:
    with pytest.raises(ValueError, match="Expected appendix 1A"):
        parse_insurance_cost_table(
            "APPENDIX TABLE 1B\n",
            appendix="1A",
            value_column="insurance_cost_single_pct",
        )


def test_with_original_sources_if_available() -> None:
    """Integration test requires locally downloaded raw files (ignored by Git)."""
    root = Path(__file__).resolve().parents[1]
    raw_dir = root / "data/raw/decent-living-standards/access-to-health"
    files = ("uninsured_2024.csv", "healtcare_affordability_2024.pdf")
    if not all((raw_dir / name).is_file() for name in files):
        pytest.skip("Original CSV/PDF are not present in this checkout")

    inputs = build_healthcare_inputs(raw_dir)
    result = build_healthcare_dataset(raw_dir)
    assert inputs.shape == (50, 7)
    assert result.shape == (50, 13)
    assert result["state_fips"].is_unique
    assert not result.isna().any().any()

    alabama = result.loc[result["state_name"].eq("Alabama")].iloc[0]
    assert alabama["uninsured_rate_pct"] == pytest.approx(8.2)
    assert alabama["insurance_cost_single_pct"] == pytest.approx(9.4)
    assert alabama["insurance_cost_family_pct"] == pytest.approx(11.7)

    texas = result.loc[result["state_name"].eq("Texas")].iloc[0]
    assert texas["uninsured_rate_pct"] == pytest.approx(16.7)

    expected_top_5 = [
        "Massachusetts",
        "New Hampshire",
        "Hawaii",
        "Oregon",
        "New York",
    ]
    top_5 = (
        result.sort_values("healthcare_score", ascending=False)["state_name"]
        .head(5)
        .tolist()
    )
    assert top_5 == expected_top_5
