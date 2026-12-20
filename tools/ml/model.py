"""8-count sequence classifier (1D-CNN + 2-layer Transformer) and isolated-count MLP baseline."""

from __future__ import annotations

from typing import Tuple

import torch
import torch.nn as nn

from .augment import CATEGORIES, DIRECTIONS, FEET, PIVOTS
from .features import NUM_FEATURES


class BarSequenceClassifier(nn.Module):
    """Lightweight 8-count sequence model over per-count aggregated kinematic features.

    Input:  (batch, 8, NUM_FEATURES)
    Output: (cat_logits, foot_logits, dir_logits, pivot_logits) each of shape (batch, 8, C)
    """

    def __init__(
        self,
        in_features: int = NUM_FEATURES,
        d_model: int = 48,
        nhead: int = 4,
        num_layers: int = 2,
        dropout: float = 0.15,
    ) -> None:
        super().__init__()
        self.input_proj = nn.Sequential(
            nn.Linear(in_features, d_model),
            nn.LayerNorm(d_model),
            nn.GELU(),
        )
        self.pos_emb = nn.Parameter(torch.randn(1, 8, d_model) * 0.02)

        self.conv_block = nn.Sequential(
            nn.Conv1d(d_model, d_model, kernel_size=3, padding=1),
            nn.GELU(),
            nn.Dropout(dropout),
            nn.Conv1d(d_model, d_model, kernel_size=1),
            nn.GELU(),
            nn.Dropout(dropout),
        )
        self.conv_norm = nn.LayerNorm(d_model)

        enc_layer = nn.TransformerEncoderLayer(
            d_model=d_model,
            nhead=nhead,
            dim_feedforward=d_model * 2,
            dropout=dropout,
            activation="gelu",
            batch_first=True,
            norm_first=True,
        )
        self.transformer = nn.TransformerEncoder(enc_layer, num_layers=num_layers, enable_nested_tensor=False)
        self.final_norm = nn.LayerNorm(d_model)

        self.cat_head = nn.Linear(d_model, len(CATEGORIES))
        self.foot_head = nn.Linear(d_model, len(FEET))
        self.dir_head = nn.Linear(d_model, len(DIRECTIONS))
        self.pivot_head = nn.Linear(d_model, len(PIVOTS))

    def forward(self, x: torch.Tensor) -> Tuple[torch.Tensor, torch.Tensor, torch.Tensor, torch.Tensor]:
        h = self.input_proj(x) + self.pos_emb[:, : x.size(1), :]
        c = self.conv_block(h.transpose(1, 2)).transpose(1, 2)
        h = self.conv_norm(h + c)
        h = self.final_norm(self.transformer(h))
        return self.cat_head(h), self.foot_head(h), self.dir_head(h), self.pivot_head(h)


class IsolatedCountMLP(nn.Module):
    """Per-count / per-frame baseline without 8-count sequence context."""

    def __init__(self, in_features: int = NUM_FEATURES, hidden: int = 48, dropout: float = 0.15) -> None:
        super().__init__()
        self.net = nn.Sequential(
            nn.Linear(in_features, hidden),
            nn.LayerNorm(hidden),
            nn.GELU(),
            nn.Dropout(dropout),
            nn.Linear(hidden, hidden),
            nn.GELU(),
        )
        self.cat_head = nn.Linear(hidden, len(CATEGORIES))
        self.foot_head = nn.Linear(hidden, len(FEET))
        self.dir_head = nn.Linear(hidden, len(DIRECTIONS))
        self.pivot_head = nn.Linear(hidden, len(PIVOTS))

    def forward(self, x: torch.Tensor) -> Tuple[torch.Tensor, torch.Tensor, torch.Tensor, torch.Tensor]:
        h = self.net(x)
        return self.cat_head(h), self.foot_head(h), self.dir_head(h), self.pivot_head(h)
