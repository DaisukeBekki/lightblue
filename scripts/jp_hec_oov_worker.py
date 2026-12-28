#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""Persistent line-buffered Japanese BERT + JP-HEC (82k cfixed, 3-seed spherical mean) worker
for on-demand OOV hyperbolic cone coordinate generation inside `lightblue`.

Protocol (UTF-8, line-buffered):
  stdin:  <japanese_word>\n
  stdout: OK <dim1>,<dim2>,...,<dim10>\n   (or ERR <reason>\n)
  EOF on stdin terminates the worker cleanly.
"""
from __future__ import annotations

import argparse
import math
import os
import sys
import warnings
from pathlib import Path

os.environ.setdefault("TOKENIZERS_PARALLELISM", "false")
os.environ.setdefault("HF_HUB_DISABLE_PROGRESS_BARS", "1")
warnings.filterwarnings("ignore")

import numpy as np
import torch
import torch.nn as nn
import torch.nn.functional as F
from transformers import AutoModel, AutoTokenizer
from transformers.utils import logging as hf_logging

hf_logging.set_verbosity_error()

JP_BERT_MODEL = "tohoku-nlp/bert-base-japanese-v3"

K = 0.1
RMIN = 2 * K / (1 + math.sqrt(1 + 4 * K * K)) + 0.001
RMAX = 0.999


def resolve_default_model_dir() -> Path:
    env_dir = os.environ.get("JP_HEC_MODEL_DIR")
    if env_dir:
        return Path(env_dir)
    lb_dir = os.environ.get("LIGHTBLUE")
    if lb_dir:
        return Path(lb_dir) / "data" / "oov_models"
    return Path(__file__).resolve().parent.parent / "data" / "oov_models"


class HECGenerator(nn.Module):
    """Hyperbolic entailment cone coordinate generator (768 -> 128 -> 11, dim=10)."""

    def __init__(self) -> None:
        super().__init__()
        self.net = nn.Sequential(nn.Linear(768, 128), nn.ReLU(), nn.Linear(128, 11))

    def forward(self, x: torch.Tensor) -> torch.Tensor:
        q = self.net(x)
        direction = F.normalize(q[..., :10], dim=-1, eps=1e-12)
        r = RMIN + (RMAX - RMIN) * torch.sigmoid(q[..., 10:])
        return direction * r


def poincare_spherical_mean(arr: np.ndarray) -> np.ndarray:
    """Average unit direction and radius across seeds: arr shape (S, 10) -> (10,)."""
    radii = np.linalg.norm(arr, axis=-1, keepdims=True).clip(RMIN, RMAX)
    dirs = arr / radii
    mean_dir = dirs.mean(axis=0)
    dir_norm = max(float(np.linalg.norm(mean_dir)), 1e-12)
    mean_dir = mean_dir / dir_norm
    mean_r = float(np.clip(radii.mean(), RMIN, RMAX))
    return (mean_dir * mean_r).astype(np.float32)


def load_bert(model_name: str, device: str) -> tuple[AutoTokenizer, AutoModel]:
    try:
        tok = AutoTokenizer.from_pretrained(model_name, local_files_only=True)
        bert = AutoModel.from_pretrained(model_name, local_files_only=True)
    except Exception:
        tok = AutoTokenizer.from_pretrained(model_name)
        bert = AutoModel.from_pretrained(model_name)
    bert.eval().to(device)
    return tok, bert


def load_hec_seeds(
    model_dir: Path, model_prefix: str = "JP_HEC_82k_cfixed"
) -> list[tuple[HECGenerator, np.ndarray, np.ndarray]]:
    models: list[tuple[HECGenerator, np.ndarray, np.ndarray]] = []
    for seed in range(3):
        ckpt_path = model_dir / f"{model_prefix}_seed{seed}" / "best.pt"
        if not ckpt_path.exists():
            raise FileNotFoundError(
                f"Checkpoint not found: {ckpt_path}\n"
                "Run `scripts/fetch-oov-models.sh` (or set JP_HEC_MODEL_DIR) to download OOV oracle models."
            )
        ck = torch.load(ckpt_path, map_location="cpu", weights_only=True)
        mod = HECGenerator()
        mod.load_state_dict(ck["state"])
        mod.eval()
        mean_np = ck["mean"].numpy().astype(np.float32)
        std_np = ck["std"].numpy().astype(np.float32)
        models.append((mod, mean_np, std_np))
    return models


class JPHECEncoder:
    def __init__(self, model_dir: Path, device: str = "cpu") -> None:
        self.device = device
        self.tok, self.bert = load_bert(JP_BERT_MODEL, device)
        self.hec_models = load_hec_seeds(model_dir)
        self.prefix_ids = self.tok.encode("これは", add_special_tokens=False)
        self.suffix_ids = self.tok.encode("です。", add_special_tokens=False)
        self.p_len = len(self.prefix_ids)
        self.s_len = len(self.suffix_ids)
        self.cache: dict[str, np.ndarray] = {}

    def encode_bert_last4(self, word: str) -> np.ndarray:
        text = f"これは{word}です。"
        ids = self.tok.encode(text, add_special_tokens=True, truncation=True, max_length=64)
        body = ids[1:-1]
        if (
            len(body) > self.p_len + self.s_len
            and body[: self.p_len] == self.prefix_ids
            and body[-self.s_len :] == self.suffix_ids
        ):
            start = 1 + self.p_len
            end = 1 + len(body) - self.s_len
        else:
            l_idx = 0
            while l_idx < self.p_len and l_idx < len(body) and body[l_idx] == self.prefix_ids[l_idx]:
                l_idx += 1
            r_idx = 0
            while (
                r_idx < self.s_len
                and (len(body) - r_idx) > (l_idx + 1)
                and body[len(body) - 1 - r_idx] == self.suffix_ids[self.s_len - 1 - r_idx]
            ):
                r_idx += 1
            start = 1 + l_idx
            end = max(start + 1, 1 + len(body) - r_idx)

        input_ids = torch.tensor([ids], dtype=torch.long, device=self.device)
        attn_mask = torch.ones_like(input_ids)
        with torch.no_grad():
            res = self.bert(
                input_ids=input_ids,
                attention_mask=attn_mask,
                output_hidden_states=True,
            )
            h = torch.stack(res.hidden_states[9:13]).mean(0)  # (1, L, 768)
            vec = h[0, start:end, :].mean(0)
        return vec.cpu().numpy().astype(np.float32)

    def predict_cone(self, word: str) -> np.ndarray:
        if word in self.cache:
            return self.cache[word]
        raw = self.encode_bert_last4(word)
        preds = []
        with torch.no_grad():
            for mod, mean_np, std_np in self.hec_models:
                x = torch.tensor((raw - mean_np) / std_np, dtype=torch.float32).unsqueeze(0)
                preds.append(mod(x).squeeze(0).numpy())
        cone = poincare_spherical_mean(np.stack(preds, axis=0))
        self.cache[word] = cone
        return cone


def resolve_device(requested: str) -> str:
    if requested != "auto":
        return requested
    if torch.cuda.is_available():
        return "cuda"
    if torch.backends.mps.is_available():
        return "mps"
    return "cpu"


def main() -> None:
    parser = argparse.ArgumentParser(description="On-demand Japanese BERT JP-HEC OOV coordinate worker")
    parser.add_argument(
        "--model-dir",
        type=Path,
        default=resolve_default_model_dir(),
        help="Directory containing JP_HEC_82k_cfixed_seed{0,1,2}/best.pt",
    )
    parser.add_argument(
        "--device",
        choices=["auto", "cpu", "mps", "cuda"],
        default=os.environ.get("LIGHTBLUE_OOV_DEVICE", "auto"),
        help="Torch device for BERT inference (default: auto -> cuda/mps/cpu)",
    )
    parser.add_argument("--verbose", action="store_true", help="Log worker events to stderr")
    args = parser.parse_args()

    device = resolve_device(args.device)
    if args.verbose:
        print(
            f"[jp_hec_oov_worker] Loading {JP_BERT_MODEL} + JP_HEC_82k_cfixed from {args.model_dir} on {device}...",
            file=sys.stderr,
            flush=True,
        )

    encoder = JPHECEncoder(args.model_dir, device=device)

    if args.verbose:
        print("[jp_hec_oov_worker] Ready.", file=sys.stderr, flush=True)

    for raw_line in sys.stdin:
        word = raw_line.strip()
        if not word:
            print("ERR empty", flush=True)
            continue
        try:
            vec = encoder.predict_cone(word)
            coords = ",".join(f"{float(v):.8f}" for v in vec)
            print(f"OK {coords}", flush=True)
        except Exception as exc:
            print(f"ERR {exc}", flush=True)


if __name__ == "__main__":
    main()
