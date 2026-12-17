#!/usr/bin/env python3
"""Build square, web-ready dish photos from the raw New College photo archive.

Workflow
--------
1. Read ``assets/photos/annotations.json``.  Each crop records the raw image,
   a normalized square box in EXIF-upright coordinates, and the dish/output it
   belongs to.
2. Crop every candidate from ``assets/photos/originals/<date>/``.
3. When several candidates share an ``output``, keep the sharpest / best-lit
   one.  An annotator can force a particular frame with ``"preferred": true``.
4. Resize to a square WebP in ``static/photos/dishes/``.
5. Merge confident crops into ``static/photos/photos.json`` so the OCaml app
   resolves them automatically.  Unlinked crops are still written for later
   review, but are not added to the menu registry.
6. Write ``assets/photos/build_report.json`` with the chosen source, crop box,
   quality metrics and SHA-256 of every source image.

Run from the repository root:

    python3 tools/build_dish_photos.py
    python3 tools/build_dish_photos.py --only sweet-and-sour-pork --dry-run
"""

from __future__ import annotations

import argparse
import hashlib
import json
import sys
from datetime import datetime, timezone
from pathlib import Path
from typing import Any

try:
    from PIL import Image, ImageFilter, ImageOps, ImageStat
except ImportError:  # pragma: no cover - friendly setup message
    sys.exit(
        "Pillow is required. Install it with:\n"
        "    python3 -m pip install --user Pillow\n"
        "or (Debian/Ubuntu): sudo apt-get install python3-pil"
    )


ROOT = Path(__file__).resolve().parents[1]
ANNOTATIONS_PATH = ROOT / "assets" / "photos" / "annotations.json"
ORIGINALS_DIR = ROOT / "assets" / "photos" / "originals"
OUTPUT_DIR = ROOT / "static" / "photos" / "dishes"
REGISTRY_PATH = ROOT / "static" / "photos" / "photos.json"
REPORT_PATH = ROOT / "assets" / "photos" / "build_report.json"
ORIGINALS_MANIFEST_PATH = ROOT / "assets" / "photos" / "originals_manifest.json"

# A 3x3 Laplacian kernel.  Its variance is a cheap, dependable blur score.
LAPLACIAN = (0, 1, 0, 1, -4, 1, 0, 1, 0)


def slugify(value: str) -> str:
    out: list[str] = []
    last_dash = False
    for ch in value.lower():
        if ch.isalnum():
            out.append(ch)
            last_dash = False
        elif not last_dash:
            out.append("-")
            last_dash = True
    return "".join(out).strip("-")


def load_annotations() -> dict[str, Any]:
    with ANNOTATIONS_PATH.open("r", encoding="utf-8") as fh:
        return json.load(fh)


def normalize_name(value: str) -> str:
    return " ".join(value.strip().lower().split())


def sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def quality_metrics(image: Image.Image) -> dict[str, float]:
    """Return sharpness, exposure and a combined ranking score for a crop."""
    gray = image.convert("L")
    edges = gray.filter(ImageFilter.Kernel((3, 3), LAPLACIAN, scale=1, offset=0))
    sharpness = float(ImageStat.Stat(edges).var[0])
    brightness = float(ImageStat.Stat(gray).mean[0])
    contrast = float(ImageStat.Stat(gray).stddev[0])

    # Penalise badly underexposed / overexposed frames without rejecting them.
    if brightness < 48.0:
        exposure = max(0.10, brightness / 48.0)
    elif brightness > 215.0:
        exposure = max(0.10, (255.0 - brightness) / 40.0)
    else:
        exposure = 1.0

    score = sharpness * exposure * (0.75 + min(contrast, 70.0) / 140.0)
    return {
        "sharpness": round(sharpness, 3),
        "brightness": round(brightness, 3),
        "contrast": round(contrast, 3),
        "exposure_factor": round(exposure, 3),
        "score": round(score, 3),
    }


def load_upright(path: Path) -> Image.Image:
    image = Image.open(path)
    return ImageOps.exif_transpose(image).convert("RGB")


def square_crop(image: Image.Image, x: float, y: float, size: float) -> tuple[Image.Image, dict[str, int]]:
    """Crop a normalized square, clamped to the image bounds."""
    width, height = image.size
    side = max(1, min(width, height, int(round(size * width))))
    left = int(round(x * width))
    # Annotations use image-width units for both x and y (see WORKFLOW.md).
    top = int(round(y * width))
    left = min(max(0, left), width - side)
    top = min(max(0, top), height - side)
    crop = image.crop((left, top, left + side, top + side))
    return crop, {"left": left, "top": top, "side": side}


def collect_groups(
    annotations: dict[str, Any], only: set[str] | None
) -> dict[str, dict[str, Any]]:
    groups: dict[str, dict[str, Any]] = {}
    for image_entry in annotations["images"]:
        raw_name = image_entry["file"]
        raw_path = ORIGINALS_DIR / image_entry["date"].replace("-", "") / raw_name
        if not raw_path.exists():
            raise FileNotFoundError(
                f"Missing original {raw_path}.  The originals archive should live in "
                f"{ORIGINALS_DIR}."
            )

        # Load each raw image at most once.
        upright = load_upright(raw_path)
        raw_sha = sha256_file(raw_path)

        for crop_entry in image_entry.get("crops", []):
            output_slug = crop_entry["output"]
            if only is not None and output_slug not in only:
                continue
            group = groups.setdefault(
                output_slug,
                {
                    "slug": output_slug,
                    "dish": crop_entry["dish"],
                    "linked": bool(crop_entry.get("linked", False)),
                    "aliases": [],
                    "notes": set(),
                    "candidates": [],
                },
            )

            if group["dish"] != crop_entry["dish"]:
                raise ValueError(
                    f"Output {output_slug!r} has conflicting dish names: "
                    f"{group['dish']!r} vs {crop_entry['dish']!r}"
                )
            group["linked"] = group["linked"] or bool(crop_entry.get("linked", False))
            group["aliases"].extend(crop_entry.get("aliases", []))
            if crop_entry.get("note"):
                group["notes"].add(crop_entry["note"])

            crop, box = square_crop(
                upright,
                float(crop_entry["x"]),
                float(crop_entry["y"]),
                float(crop_entry["size"]),
            )
            metrics = quality_metrics(crop)
            group["candidates"].append(
                {
                    "source": raw_name,
                    "date": image_entry["date"],
                    "time": image_entry.get("time"),
                    "meal": image_entry.get("meal"),
                    "x": float(crop_entry["x"]),
                    "y": float(crop_entry["y"]),
                    "size": float(crop_entry["size"]),
                    "box": box,
                    "preferred": bool(crop_entry.get("preferred", False)),
                    "confidence": crop_entry.get("confidence", "unknown"),
                    "note": crop_entry.get("note", ""),
                    "source_sha256": raw_sha,
                    "metrics": metrics,
                    "image": crop,
                }
            )

    return groups


def choose_candidate(group: dict[str, Any]) -> dict[str, Any]:
    candidates = group["candidates"]
    preferred = [c for c in candidates if c["preferred"]]
    if len(preferred) > 1:
        raise ValueError(
            f"Output {group['slug']!r} has multiple preferred candidates: "
            + ", ".join(c["source"] for c in preferred)
        )
    if preferred:
        chosen = preferred[0]
        reason = "preferred_by_annotator"
    else:
        chosen = max(candidates, key=lambda c: c["metrics"]["score"])
        reason = "highest_quality_score"
    chosen["selection_reason"] = reason
    return chosen


def save_webp(image: Image.Image, destination: Path, quality: int, size: int) -> None:
    destination.parent.mkdir(parents=True, exist_ok=True)
    resized = image.resize((size, size), Image.Resampling.LANCZOS)
    resized.save(destination, "WEBP", quality=quality, method=6)


def update_registry(groups: dict[str, dict[str, Any]]) -> None:
    if REGISTRY_PATH.exists():
        with REGISTRY_PATH.open("r", encoding="utf-8") as fh:
            registry = json.load(fh)
    else:
        registry = {}

    for group in groups.values():
        if not group["linked"]:
            continue
        names = [group["dish"], *group["aliases"]]
        for name in names:
            key = normalize_name(name)
            if key:
                registry[key] = f"dishes/{group['slug']}.webp"

    # Drop stale real-photo bindings left behind by renamed/removed outputs.
    # SVG fallbacks and other non-"dishes/" bindings are preserved.
    for key, value in list(registry.items()):
        if isinstance(value, str) and value.startswith("dishes/") and not (ROOT / "static" / "photos" / value).exists():
            del registry[key]

    with REGISTRY_PATH.open("w", encoding="utf-8") as fh:
        json.dump(dict(sorted(registry.items())), fh, indent=2, ensure_ascii=False)
        fh.write("\n")


def write_originals_manifest() -> None:
    """Record every preserved original so the archive can be audited later."""
    originals: list[dict[str, Any]] = []
    for path in sorted(ORIGINALS_DIR.rglob("*.jpg")):
        with Image.open(path) as image:
            width, height = image.size
            orientation = image.getexif().get(274, 1)
        originals.append(
            {
                "path": str(path.relative_to(ROOT)),
                "date": path.parent.name,
                "bytes": path.stat().st_size,
                "width": width,
                "height": height,
                "exif_orientation": orientation,
                "sha256": sha256_file(path),
            }
        )

    payload = {
        "generated_at": datetime.now(timezone.utc).isoformat(timespec="seconds"),
        "count": len(originals),
        "note": "Originals are preserved untouched under assets/photos/originals/<YYYYMMDD>/.",
        "originals": originals,
    }
    with ORIGINALS_MANIFEST_PATH.open("w", encoding="utf-8") as fh:
        json.dump(payload, fh, indent=2, ensure_ascii=False)
        fh.write("\n")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--size", type=int, default=512, help="output square size in px (default 512)")
    parser.add_argument("--quality", type=int, default=82, help="WebP quality 0-100 (default 82)")
    parser.add_argument("--only", action="append", default=None, help="only build this output slug (repeatable)")
    parser.add_argument("--dry-run", action="store_true", help="compute choices but do not write files")
    parser.add_argument("--no-registry", action="store_true", help="do not update static/photos/photos.json")
    args = parser.parse_args()

    if not ANNOTATIONS_PATH.exists():
        sys.exit(f"Annotations not found: {ANNOTATIONS_PATH}")
    if not ORIGINALS_DIR.is_dir():
        sys.exit(f"Originals directory not found: {ORIGINALS_DIR}")

    annotations = load_annotations()
    only = set(args.only) if args.only else None
    groups = collect_groups(annotations, only)
    if not groups:
        sys.exit("No crops matched the requested filters.")

    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    report_outputs: list[dict[str, Any]] = []

    for slug in sorted(groups):
        group = groups[slug]
        chosen = choose_candidate(group)
        destination = OUTPUT_DIR / f"{slug}.webp"

        if not args.dry_run:
            save_webp(chosen["image"], destination, args.quality, args.size)

        report_outputs.append(
            {
                "slug": slug,
                "dish": group["dish"],
                "aliases": sorted(set(group["aliases"])),
                "linked": group["linked"],
                "file": f"static/photos/dishes/{slug}.webp",
                "source": chosen["source"],
                "date": chosen["date"],
                "time": chosen["time"],
                "meal": chosen["meal"],
                "crop": {
                    "x": chosen["x"],
                    "y": chosen["y"],
                    "size": chosen["size"],
                    "pixels": chosen["box"],
                },
                "selection_reason": chosen["selection_reason"],
                "confidence": chosen["confidence"],
                "metrics": chosen["metrics"],
                "candidate_count": len(group["candidates"]),
                "candidates": [
                    {
                        "source": cand["source"],
                        "date": cand["date"],
                        "preferred": cand["preferred"],
                        "metrics": cand["metrics"],
                        "note": cand["note"],
                        "source_sha256": cand["source_sha256"],
                    }
                    for cand in group["candidates"]
                ],
                "notes": sorted(group["notes"]),
            }
        )

        wrote = "dry-run" if args.dry_run else f"{destination.stat().st_size / 1024:.1f} KiB"
        print(
            f"{slug:70s} <- {chosen['source']:34s} "
            f"score={chosen['metrics']['score']:9.1f}  {wrote}"
        )

    if not args.dry_run and not args.no_registry:
        update_registry(groups)
        print(f"Updated registry: {REGISTRY_PATH.relative_to(ROOT)}")

    report = {
        "generated_at": datetime.now(timezone.utc).isoformat(timespec="seconds"),
        "settings": {
            "size_px": args.size,
            "webp_quality": args.quality,
            "candidates": "preferred flag wins, otherwise highest combined sharpness/exposure score",
        },
        "counts": {
            "outputs": len(report_outputs),
            "linked": sum(1 for o in report_outputs if o["linked"]),
            "unlinked": sum(1 for o in report_outputs if not o["linked"]),
            "raw_candidates": sum(o["candidate_count"] for o in report_outputs),
        },
        "outputs": report_outputs,
    }
    if not args.dry_run:
        REPORT_PATH.parent.mkdir(parents=True, exist_ok=True)
        with REPORT_PATH.open("w", encoding="utf-8") as fh:
            json.dump(report, fh, indent=2, ensure_ascii=False)
            fh.write("\n")
        write_originals_manifest()
        print(f"Wrote report: {REPORT_PATH.relative_to(ROOT)}")
        print(f"Wrote originals manifest: {ORIGINALS_MANIFEST_PATH.relative_to(ROOT)}")
        print(
            f"Built {report['counts']['outputs']} images "
            f"({report['counts']['linked']} linked, {report['counts']['unlinked']} unlinked) "
            f"from {report['counts']['raw_candidates']} candidate crops."
        )

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
