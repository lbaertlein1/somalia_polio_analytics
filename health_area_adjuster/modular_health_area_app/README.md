# Health area mapping app

Shiny app for drawing the areas used in polio campaigns: the campaign scope of a district, its health areas, and (where the campaign uses them) team areas. Maps are stored in PostgreSQL. The user guide is in `www/guide/`.

## Running it

```sh
Rscript -e "shiny::runApp()"    # needs .env with the database login
Rscript deploy.R                # deploys to shinyapps.io
```

The `data/` folder is not in git. The app needs these files there, and `deploy.R` sends them along:

| File | Made by |
|---|---|
| `boundary_sets/<set>/districts_shp.Rds` | district boundaries |
| `friction/<set>/district_standardized/*.tif` | `scripts/build_national_friction_surface.R` |
| `boundary_lines/somalia_primary_lines.rds` | `scripts/build_boundary_lines.R` |
| `boundary_lines/rivers.rds` | `scripts/build_river_lines.R` |
| `streets/<district>.rds` | `scripts/build_street_lines.R` |
| `som_u5_population_2026_100m.tif` | WorldPop |

Without the river or street files the app still runs, but borders do not follow them.

## How a map is made

1. **Opening a district.** A new map starts empty, from another campaign's saved boundaries, or from where its teams went (`tabs/intro/`). The last two are offered only if the district boundary is the same in both campaigns.
2. **Drawing.** `mod_initial_health_area_generation.R` grows areas from the coordination sites (or team starting points) by travel and population. With team tracks, `helpers/track_drawing.R` decides first where teams clearly went. Areas do not grow across the Jubba or Shabelle except at a crossing.
3. **Clean-up.** Every outline then goes through `clean_edited_boundary()`, described below. It runs after drawing, on Save and Submit, and after each drag in Refine.
4. **Save, Submit, Publish.** Save keeps the work in the session and in the user's draft. Submit writes a new version. Publishing is a separate step on the dashboard.

## Shared code for the three map tabs

| File | What it does |
|---|---|
| `helpers/boundary_editor.R` | Painting, Refine, Save, Submit, undo and drafts, once for scope, health areas and team areas. A tab supplies its own canvas, names and storage. Only painted patches are redrawn; other borders stay as they were. |
| `helpers/boundary_engine.R` | `clean_boundaries()`: no gaps, overlaps, spikes or stray parts, and neighbours share the same border points. |
| `helpers/rivers.R` | The Jubba and Shabelle and their crossings (mapped bridges, and main roads over the river). Ground on the far bank within 300 m goes to the neighbour there. |
| `helpers/street_follow.R` | Moves borders onto streets, city-section lines and rivers. After a drag, only the stretch that moved. |
| `helpers/track_drawing.R` | Which team tracks count (Days 1–4, no FETP teams, valid points) and drawing from them. |
| `www/paint-app.js` | The map in the browser. |

A new rule for borders belongs in the engine, not in a tab, so all three tabs get it.

## Database tables used by these features

`scripts/create_db_v2.R` holds the definitions.

- `map_autosaves`: one draft per user, map and version. Deleted when the map is submitted or the draft discarded.
- `campaign_tracks`: team tracks for drawing. To add a campaign, put its days in `TRACK_DAYS` (`helpers/track_drawing.R`) and run `scripts/store_campaign_tracks.R`.
- `campaigns.team_areas_enabled`: whether the campaign maps team areas. The app's login does not own this table, so the owner has to add the column.

## Tests

See `tests/README.md`. The scripts in `scripts/cleanup/` were used by hand on the November 2026 maps; the app no longer depends on them.
