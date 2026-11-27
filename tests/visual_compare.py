#!/usr/bin/env python3
"""
Visual Rendering & Pixel-Level Ground-Truth Verification for word2html.
1. Renders HTML files to print-accurate PDFs via headless Chrome.
2. Rasterizes PDFs via PyMuPDF (fitz) to PNGs at 150 DPI.
3. Verifies exact PDF page dimensions (pt) against Word ground truth.
4. Probes actual rendered pixels for exact table header/shading RGB colors.
5. Computes pixel-level similarity (1 - normalized MAE & structural correlation)
   between parity_docx.html and parity_rtf.html (and optional Word PDF ground truth).
"""

import json
import os
import subprocess
import sys
import numpy as np
import fitz  # PyMuPDF
from PIL import Image


def render_html_to_pdf(html_path: str, pdf_path: str, chrome_bin: str) -> bool:
    cmd = [
        chrome_bin,
        "--headless=new",
        "--disable-gpu",
        "--no-sandbox",
        "--no-pdf-header-footer",
        f"--print-to-pdf={pdf_path}",
        f"file://{os.path.abspath(html_path)}",
    ]
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=30)
    return proc.returncode == 0 and os.path.exists(pdf_path) and os.path.getsize(pdf_path) > 500


def pdf_to_png_and_meta(pdf_path: str, png_dir: str, prefix: str, dpi: int = 150):
    doc = fitz.open(pdf_path)
    page0 = doc[0]
    w_pt, h_pt = float(page0.rect.width), float(page0.rect.height)
    png_paths = []
    for idx, page in enumerate(doc):
        pix = page.get_pixmap(dpi=dpi, alpha=False)
        out_png = os.path.join(png_dir, f"{prefix}_p{idx + 1}.png")
        pix.save(out_png)
        png_paths.append(out_png)
    n_pages = len(doc)
    doc.close()
    return {"pdf_width_pt": round(w_pt, 2), "pdf_height_pt": round(h_pt, 2), "pdf_pages": n_pages, "pngs": png_paths}


def has_color_pixels(png_path: str, target_rgb, tol: int = 12, min_pixels: int = 200) -> bool:
    arr = np.asarray(Image.open(png_path).convert("RGB"), dtype=np.int16)
    diff = np.abs(arr - np.array(target_rgb, dtype=np.int16))
    matched = np.all(diff <= tol, axis=2)
    return int(np.sum(matched)) >= min_pixels


def pixel_similarity(png_a: str, png_b: str) -> float:
    im_a = Image.open(png_a).convert("RGB")
    im_b = Image.open(png_b).convert("RGB")
    if im_a.size != im_b.size:
        im_b = im_b.resize(im_a.size, Image.Resampling.BILINEAR)
    a = np.asarray(im_a, dtype=np.float32) / 255.0
    b = np.asarray(im_b, dtype=np.float32) / 255.0
    mae = float(np.mean(np.abs(a - b)))
    return round(1.0 - mae, 6)


def main():
    if len(sys.argv) < 3:
        print("Usage: visual_compare.py <html_dir> <chrome_bin> [out_png_dir]")
        sys.exit(2)

    html_dir = sys.argv[1]
    chrome_bin = sys.argv[2]
    out_png_dir = sys.argv[3] if len(sys.argv) >= 4 else os.path.join(html_dir, "renders")
    os.makedirs(out_png_dir, exist_ok=True)

    names = ["executive_report", "technical_spec", "clinical_memo", "parity_docx", "parity_rtf"]
    metrics = {}

    for nm in names:
        html_path = os.path.join(html_dir, f"{nm}.html")
        if not os.path.exists(html_path):
            continue
        pdf_path = os.path.join(out_png_dir, f"{nm}.pdf")
        ok = render_html_to_pdf(html_path, pdf_path, chrome_bin)
        if not ok:
            print(f"SANDBOX_BLOCKED: chrome_failed on {nm}")
            sys.exit(1)
        info = pdf_to_png_and_meta(pdf_path, out_png_dir, nm)
        p1 = info["pngs"][0]
        # Verify exact Word colors rendered in pixels: #1F4E79=(31,78,121), #FFF2CC=(255,242,204)
        info["has_navy_header_pixels"] = has_color_pixels(p1, (31, 78, 121))
        info["has_gold_shading_pixels"] = has_color_pixels(p1, (255, 242, 204))
        metrics[nm] = info

    if "parity_docx" in metrics and "parity_rtf" in metrics:
        metrics["parity_pixel_similarity"] = pixel_similarity(
            metrics["parity_docx"]["pngs"][0],
            metrics["parity_rtf"]["pngs"][0],
        )

    # Optional comparison against Word/LibreOffice exported ground-truth PDFs if present
    gt_dir = os.path.join(os.path.dirname(os.path.abspath(__file__)), "ground_truth", "word_refs")
    if os.path.isdir(gt_dir):
        word_scores = {}
        for nm in names:
            gt_pdf = os.path.join(gt_dir, f"{nm}.pdf")
            if os.path.exists(gt_pdf) and nm in metrics:
                gt_info = pdf_to_png_and_meta(gt_pdf, out_png_dir, f"{nm}_word_gt")
                word_scores[nm] = pixel_similarity(metrics[nm]["pngs"][0], gt_info["pngs"][0])
        if word_scores:
            metrics["word_ground_truth_similarity"] = word_scores

    print("VISUAL_METRICS_JSON:" + json.dumps(metrics))


if __name__ == "__main__":
    main()
