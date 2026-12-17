# Reusable food-photo processing workflow

Use this guide whenever a new batch of dining-hall photos needs to be archived,
identified, cropped, and added to the menu site. Keep the originals and the crop
annotations as the source of truth; the WebP files and photo registry are
generated from them.

## Project files

| Path | Purpose |
| --- | --- |
| `assets/photos/originals/<YYYYMMDD>/` | Untouched source images, grouped by date |
| `assets/photos/annotations.json` | Dish identification, crop boxes, and link decisions |
| `assets/photos/originals_manifest.json` | Original file hashes and image metadata |
| `assets/photos/build_report.json` | Generated crop choices and image-quality metrics |
| `tools/build_dish_photos.py` | Builds square WebP crops and updates the registry |
| `static/photos/dishes/` | Generated WebP images used by the site |
| `static/photos/photos.json` | Exact menu-name-to-image mappings used by the app |

See `assets/photos/README.md` for the current archive's details and quick build
commands.

## Procedure

### 1. Establish the batch context

Before editing files, record:

- The dining hall/location.
- The photo dates and the meal associated with each photo.
- The source of the menu for each date and meal (use the project's menu endpoint
  or cached menu data when available).
- Any known labels, station context, or notes supplied with the images.

Use filename timestamps as a starting point, not proof of a meal or dish. Typical
meal windows for this archive are breakfast 07:00–11:00, lunch 11:00–14:00, and
dinner 17:00–21:00. If the menu or labels cannot confirm an identification,
record the uncertainty and leave the crop unlinked.

### 2. Preserve and inventory originals

1. List the archive contents and check for duplicate filenames before extracting.
2. Extract each source image into `assets/photos/originals/<YYYYMMDD>/`.
3. Keep the original bytes unchanged. Do not rotate, recompress, rename, or
   overwrite originals; EXIF orientation is applied during image processing.
4. Add or update `originals_manifest.json` with the original paths, dimensions,
   EXIF orientation, byte sizes, and SHA-256 hashes.
5. Record a mapping from every source filename to its date and any relevant
   context. Keep the archive too if project policy requires it; the preserved
   originals must not depend on the zip remaining available.

If two batches contain the same filename, do not overwrite one with the other.
Use a collision-safe filename and update the annotation and source mapping
consistently.

### 3. Review the photos and identify dishes

1. Apply EXIF orientation for visual review, matching the builder's
   `ImageOps.exif_transpose` behavior.
2. Make contact sheets of the originals. Review nearby frames together because
   one frame may show a dish while another shows its label or a better angle.
3. Compare visible food and labels with the menu for the matching date and meal.
   The menu helps identify candidates, but does not prove that a dish is visible
   in the photo.
4. Create separate crop annotations for separate dishes in a multi-dish image.
5. When several frames show the same dish, prefer the clearest, best-lit frame
   that also gives the dish a good composition. Sharpness/exposure scores are
   useful aids, not substitutes for visual review.
6. If the identity is uncertain, it is fine to create a crop for review, but set
   `"linked": false`. Do not send uncertain photos to the website.

Use the menu's exact dish name as `dish`. Add `aliases` only for exact alternate
menu names that should resolve to the same photo. Keep dish slugs stable where
possible, because they are the generated filenames.

### 4. Add crop annotations

Add each source image to the `images` array in `annotations.json`. Include its
filename, ISO date, time, meal, a short image note, and one crop object per
identified dish. Crop fields include:

- `output`: stable output slug and WebP filename.
- `dish`: canonical menu name.
- `aliases`: optional exact alternate menu names.
- `linked`: whether the photo is sufficiently identified for the UI.
- `x`, `y`, `size`: square crop box.
- `confidence` and `note`: review hints.
- `preferred`: optional; use on exactly one candidate when choosing between
  duplicate frames manually.

**Coordinate convention:** the current builder applies EXIF orientation, then
uses `x * image_width` for the left edge, `y * image_width` for the top edge,
and `size * image_width` for both square-crop dimensions. Therefore all three
coordinates are measured in units of image width, including `y`. The crop is
clamped to the image bounds. Keep this convention unless the builder and all
existing annotations are deliberately migrated together.

For good framing, first find the visible extent of the dish, then choose a box
that includes the complete food and a modest margin. Do not simply make the crop
as tight as possible. Check all four edges: a dish or portion that touches an
edge may be clipped in the final square. If the dish is near a source-image
edge, account for that when placing the box.

### 5. Choose among duplicate crops

The builder groups crops with the same `output` slug. By default, it selects the
candidate with the best computed sharpness/exposure/contrast score. Set
`"preferred": true` on exactly one candidate to override that choice when visual
composition or dish coverage matters more than the score. More than one
preferred candidate for a slug is an error.

Record why a candidate was preferred in its `note`, especially when choosing a
wider or slightly softer frame to keep the whole dish visible. Do not rely on
the score alone: a sharp crop can still cut off the food or focus on the wrong
part of the frame.

### 6. Build the site images

From the repository root, validate the annotation JSON and build all images:

```bash
python3 -m json.tool assets/photos/annotations.json >/dev/null
python3 tools/build_dish_photos.py
```

The builder applies EXIF orientation, crops and resizes each candidate to a
square WebP under `static/photos/dishes/`, chooses one candidate per output,
updates `static/photos/photos.json` for linked dishes, and writes the build
report and originals manifest.

Install Pillow if the builder reports that it is missing:

```bash
python3 -m pip install --user Pillow
```

Use `--dry-run` to inspect candidate choices without writing generated files.
`--only <slug>` is useful for focused investigation, but a filtered build also
produces a filtered report; run the normal full build before considering the
batch complete. Example:

```bash
python3 tools/build_dish_photos.py --only fried-rice --dry-run
```

### 7. Visually QA the generated results

Review the actual WebP outputs, preferably in a labeled contact sheet, at
roughly the size they will appear on the site. Check that:

- The intended dish is recognizable and occupies a useful part of the frame.
- The full food is visible, with margin where the source allows it.
- The crop is not mostly empty tray, counter, neighboring dishes, or utensils.
- A multi-dish image has not accidentally mixed neighboring items into a crop.
- The selected duplicate is both visually well-framed and acceptably sharp and
  exposed.
- Linked names and aliases match the menu spelling and the generated registry.
- Uncertain crops remain unlinked.

If a result is too tight, too low/high, or otherwise poorly composed, change the
annotation and rebuild. Do not hand-edit a generated WebP: it will be replaced
on the next build.

### 8. Validate and summarize

Before finishing:

1. Confirm every expected output exists under `static/photos/dishes/`.
2. Check `assets/photos/build_report.json` for the selected source, crop box,
   selection reason, and candidate count.
3. Check `static/photos/photos.json` for the exact linked dish names.
4. Confirm originals are still present and their manifest hashes are unchanged.
5. Run the project's tests when the required tools are installed (for example,
   `dune runtest`).
6. Summarize the number of sources and outputs, notable uncertain dishes, crop
   changes, and any checks that could not be run.

## Reusable task brief

For a future batch, this can be given to an image-processing agent along with
the archive and any menu endpoint/context:

> Process the provided dining-hall image archive using
> `assets/photos/WORKFLOW.md`. Preserve source images unchanged under
> `assets/photos/originals/<YYYYMMDD>/`; use date, time, location, station labels,
> and the menu for that date/meal to identify dishes. Add or update
> `assets/photos/annotations.json`, creating separate crops for distinct dishes
> in multi-dish frames. Keep uncertain crops unlinked. For duplicate images,
> choose the best overall frame, considering full-dish composition as well as
> sharpness and exposure; use `preferred` and explain the choice when the
> automatic score would select a worse crop. Inspect the generated WebPs for
> clipping and excess empty space, then run the full build so the report and
> photo registry are current. Do not delete or alter existing originals or
> unrelated project work. Finish with validation results and a summary of what
> changed.

