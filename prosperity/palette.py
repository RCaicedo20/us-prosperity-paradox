"""Shared Afterglow palette for Matplotlib, Plotly, and dashboard code.

Read source-of-truth assets/afterglow_palette.json. No Streamlit dependency.
This module is optional: importing it does not change matplotlib defaults.
"""

from __future__ import annotations

import json
from pathlib import Path

PALETTE_FILE = Path(__file__).resolve().parents[2] / "assets/afterglow_palette.json"
PALETTE = json.loads(PALETTE_FILE.read_text(encoding="utf-8"))

FOUNDATIONS = PALETTE["foundations"]
DOMAINS = PALETTE["domains"]
SURFACES = PALETTE["surface"]
FUNCTIONAL = PALETTE["functional"]
CATEGORICAL = PALETTE["categorical"]
SEQUENTIAL = PALETTE["sequential"]
CORRELATION_DIVERGING = PALETTE["diverging_correlation"]


def domain_color(domain: str, *, dark: bool = True) -> str:
    """Color for one of three main datasets; use dark=False on paper."""
    mode = "dark" if dark else "light"
    if domain not in DOMAINS[mode]:
        raise ValueError(f"Unknown domain {domain!r}; expected {list(DOMAINS[mode])}")
    return DOMAINS[mode][domain]


def sequential_colors(domain: str, *, dark: bool = True) -> list[str]:
    """Ten-color scale for within-domain continuous values, ascending."""
    return SEQUENTIAL["dark" if dark else "light"][domain].copy()


def plotly_layout(*, dark: bool = True) -> dict:
    """Options for fig.update_layout(**plotly_layout(dark=True))."""
    mode = "dark" if dark else "light"
    s = SURFACES[mode]
    return {
        "paper_bgcolor": s["card"],
        "plot_bgcolor": s["card"],
        "font": {"color": s["text"], "family": "Arial, sans-serif", "size": 12},
        "colorway": CATEGORICAL[mode],
        "xaxis": {"gridcolor": s["grid"], "linecolor": s["border"], "zerolinecolor": s["grid"]},
        "yaxis": {"gridcolor": s["grid"], "linecolor": s["border"], "zerolinecolor": s["grid"]},
        "margin": {"l": 65, "r": 20, "t": 55, "b": 60},
        "hoverlabel": {"bgcolor": s["elevated"], "font_color": s["text"]},
    }


def style_matplotlib(*, dark: bool = True) -> None:
    """Apply project defaults on demand to the current Matplotlib session.

    Call once before creating graphs; don't run on import.
    """
    import matplotlib as mpl

    mode = "dark" if dark else "light"
    s = SURFACES[mode]
    mpl.rcParams.update(
        {
            "figure.facecolor": s["background"],
            "axes.facecolor": s["card"],
            "savefig.facecolor": s["card"],
            "text.color": s["text"],
            "axes.labelcolor": s["text"],
            "axes.edgecolor": s["border"],
            "xtick.color": s["text_secondary"],
            "ytick.color": s["text_secondary"],
            "grid.color": s["grid"],
            "axes.prop_cycle": mpl.cycler(color=CATEGORICAL[mode]),
            "font.family": "DejaVu Sans",
            "font.size": 11,
            "axes.spines.top": False,
            "axes.spines.right": False,
            "axes.grid": False,
        }
    )