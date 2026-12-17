# Unofficial UofT Dining Halls Menus

University of Toronto Dining Halls menu website. Information sourced from [Menu Nutritional Information](https://fso.ueat.utoronto.ca/FSO/ServiceMenuReport/Today) and repackaged with a nicer UI.

Frontend implemented with server-side rendering; backend in OCaml and Dream. Built using Gemini-3.8-Flash.

## Development

### Local Development

```bash
eval $(opam env --switch=default)
export OCAMLPARAM='_,ccopt=-L/opt/homebrew/lib'
dune build
dune exec bin/main.exe
```

The server runs on `http://localhost:8080`.

### Docker Build

```bash
docker build -t uoft-dining-menu .
docker run -p 8080:8080 -v menu_cache:/app/cache uoft-dining-menu
```

Or using Docker Compose:

```bash
docker compose up -d
```

### Telemetry (MiniMonitor)

HTTP endpoint hits (excluding `/static/**` and `/up`) can be sent asynchronously to MiniMonitor via OTLP/HTTP JSON (`POST <MINIMONITOR_URL>/v1/logs`). Telemetry is disabled when either `MINIMONITOR_URL` or `MINIMONITOR_TOKEN` is unset.

| Variable | Required | Default | Description |
| --- | --- | --- | --- |
| `MINIMONITOR_URL` | Yes | — | MiniMonitor base URL (e.g. `http://localhost:8080`) |
| `MINIMONITOR_TOKEN` | Yes | — | Ingest bearer token from MiniMonitor's **Ingest tokens** page |
| `MINIMONITOR_SERVICE_NAME` | No | `uoft-better-menus` | `service.name` resource attribute |
| `MINIMONITOR_HOST_NAME` | No | system hostname | `host.name` resource attribute |
| `PORT` | No | `8080` | HTTP port for the menu server (change if MiniMonitor uses `8080`) |

Example local run alongside MiniMonitor:

```bash
export PORT=8081
export MINIMONITOR_URL=http://localhost:8080
export MINIMONITOR_TOKEN=your-ingest-token
dune exec bin/main.exe
```

## TODO

- [ ] Setup header with about and link to github repo.
- [x] procure all the photos of different food.
- [ ] setup periodic scraping to serve pages faster

## Dish photos

Real dining-hall photos live in `static/photos/dishes/` as 512px WebP files.
They are generated from the untouched originals in `assets/photos/originals/`
using the crop annotations in `assets/photos/annotations.json`:

```bash
python3 tools/build_dish_photos.py
```

The builder chooses the sharpest / best-exposed frame when several photos show
the same dish, updates `static/photos/photos.json`, and records the chosen
source, crop box, quality scores, and original SHA-256 hashes in
`assets/photos/build_report.json`.  See `assets/photos/README.md` for the
annotation format and linking rules.


## Scraper

#### 1. Dry-Run / Probe Mode (No DB Writes)
  
Test a specific date range without writing to the database:

python3 tools/historical_scraper.py --probe --start 2026-11-01 --end 2026-11-05

#### 2. Overnight Run (e.g. 3 Years)

Start the overnight scraping run (you can leave it running in a terminal or tmux session):

python3 tools/historical_scraper.py --start 2023-09-01 --end 2026-11-10 --delay 2.5 --db data/uoft_menus_history.sqlite         

(If interrupted, simply rerun the exact same command to resume from where it left off).

#### 3. Inspect Summary & Edge Cases

Check database statistics, top recurring dishes, and logged edge cases:

python3 tools/historical_scraper.py --summary --db data/uoft_menus_history.sqlite

#### 4. Compress Database

Generate the compressed .sqlite.zst or .sqlite.gz archive:

python3 tools/historical_scraper.py --compress --db data/uoft_menus_history.sqlite
