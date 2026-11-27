# geoverbal

`geoverbal` is an early R package for asking open-ended geospatial questions in
plain language. It discovers raster, vector, and tabular data in the active
RStudio project (or working directory), as well as loaded R objects. An AI model
proposes R code and identifies the data it intends to use. You review both
before the package runs the code in a separate R process.

The assistant is not limited to a fixed set of spatial functions. Its ability
to answer a request depends on the model, available R packages, and data. Check
the proposed analysis and result, especially coordinate systems, units, and
statistical choices.

## Install

Use R 4.1 or newer. Install the package and everything the chat pane needs
straight from GitHub:

```r
install.packages("remotes")
remotes::install_github("sandesh339/Geoverbal")
```

On Windows and macOS, `sf` and `terra` install as ready-made binaries. On
Linux, install the GDAL, GEOS, and PROJ system libraries first. Interactive
maps also need a widget package such as `leaflet`.

Then add your API key (see the next section) and open the chat pane with
`geoverbal::geo_chat_window()`.

### Develop locally

Open `geoverbal.Rproj` in RStudio. After editing package code, reinstall with
`install.packages(".", repos = NULL, type = "source")`. To keep the
development copy apart from your main library, install into a project folder
instead (`lib = ".r-lib"`) and put it first on the search path with
`.libPaths(c(normalizePath(".r-lib"), .libPaths()))`.

## Connect a model

Each person uses their own API key. You do not need to create the key file by
hand:

```r
library(geoverbal)
geo_setup_key()
```

This writes a `.Renviron` file with an empty `OPENAI_API_KEY=` line into your
project folder and opens it. Then:

1. Paste your key right after the `=` sign, with no spaces or quotes.
2. Save the file.
3. Restart R (in RStudio: Session > Restart R).

An existing `.Renviron` is never overwritten. If you cloned this repository,
you can instead copy the placeholder file `.Renviron.example` to `.Renviron`
and fill it in the same way. Never commit or share `.Renviron`; in this
repository it is excluded from Git and package builds.

The model receives your request and
catalog metadata such as file names, field names, coordinate systems, and extents.
The package does not send full raster cells or vector features as part of the
catalog.

```r
library(geoverbal)
agent <- geo_agent_openai()            # or:
agent <- geo_agent_llm("anthropic")    # needs ANTHROPIC_API_KEY
agent <- geo_agent_llm("ollama", model = "llama3.2")   # a local model, no key
```

`geo_agent_llm()` works with any provider that has an `ellmer::chat_*()`
function. `ellmer` chooses the provider's current default model unless you pass
`model =`. To change what the chat pane uses by default, set
`options(geoverbal.provider = "anthropic", geoverbal.model = "...")`, for
example in `.Rprofile`. If a key is missing, expired, or rate-limited, the
reply says so in plain words. For anything else, supply your own function with
`new_geo_agent(planner = ...)`; it must return the documented JSON proposal.

## Ask, review, and run

```r
catalog <- geo_catalog()
catalog$entries[, c("id", "kind", "details", "columns", "crs")]

plan <- ask_geo("Map average rainfall by county", agent = agent)
print(plan)  # selected data, assumptions, and complete R code

if (identical(plan$status, "ready")) {
  answer <- run_geo(plan, approved = TRUE)
  print(answer)
  answer$result
}
```

The catalog labels each source with an ID such as `file:data/rainfall.tif` or
`obj:counties`. You can point to data in the request or pass exact IDs:

```r
plan <- ask_geo(
  "Summarize rainfall within counties",
  agent = agent,
  sources = c("file:data/rainfall.tif", "obj:counties")
)
```

If several files are plausible, the assistant can return `status =
"needs_input"` with a question and source options. You choose IDs and ask
again. It never silently substitutes different IDs after you supply them.
The catalog ranks likely data by names and metadata; the model makes the final
selection, and you see it before execution.
If the model shortens a unique file ID (for example, `file:roads.shp` instead
of `file:sample_data/roads.shp`), Geoverbal resolves it to the catalog ID and
updates literal `geo_data` references in the proposed code. If the name is
unknown or matches several files, it asks you to choose rather than guessing.

`run_geo()` writes the proposed code, a result file, every plot the code draws,
and a `manifest.json` with source provenance and attempts under
`.geoverbal-runs`. The returned object also carries the code's warnings and
messages, a text or table preview, and, for an htmlwidget result such as a
leaflet map, a saved interactive page. A spatial result is plotted
automatically when the code draws nothing itself.

The code runs in a separate background R process that stays alive between
runs, so packages such as terra load once instead of on every run. Each run
still starts clean: objects, attached packages, options, and the working
directory are reset afterwards. `run_geo(worker = "fresh")` starts a new
process for one run, and `geo_stop_workers()` closes the background processes.
The process uses your normal file permissions; it is not a security sandbox.
A run that exceeds `timeout` seconds is stopped.

To build on a result, pass the earlier run to the next request. Its saved
result is offered to the model as the source `result:last`:

```r
first <- run_geo(plan, approved = TRUE)
next_plan <- ask_geo("Now keep only the forest class", agent = agent, previous = first)
```

Old run folders are pruned before each run: the newest 30 are kept, up to
500 MB in total. Change that with `options(geoverbal.keep_runs = ,
geoverbal.max_run_mb = )`, use `Inf` to keep everything, or call
`geo_clean_runs()` yourself.

By default, the package does not revise and rerun failed code. A positive
`retries` value explicitly allows automatic model revisions.

## Questions that do not need code

Not every request should produce code. The assistant picks one of three
replies for each message:

- **ready**: runnable R code plus the sources it uses. You review it, then run it.
- **answer**: a text reply for explanations, such as how a function works, what
  an error means, or how to approach a problem. Nothing runs and there is nothing
  to approve. In the chat pane, the model marks an answer with `offer_code` when R could
  run what it described, and only then does **Turn this into code** appear.
- **needs_input**: a question about which data to use.

The assistant is told not to state specific values (counts, means, ranges) in an
answer unless they appear in the catalog metadata, the conversation, or an
inspection result. If you need real numbers, it should propose code that computes them.

Earlier messages, the latest proposed code, and the latest run outcome are sent
with each request, so follow-ups such as "explain that code" or "why did it fail"
work. `ask_geo(history = )` accepts the same context directly.

Session objects that are not tables or spatial data (longer vectors, matrices,
lists, fitted models) are cataloged as `obj:<name>` with kind `object`, up to
50. Single values and short vectors are treated as settings and skipped.

### Optional read-only inspection

If you enable inspection, the model can ask the package to read a few rows and
summary statistics from cataloged sources before it answers. In the chat pane
the same switch also lets the model see a short preview of the latest result,
so it can describe an output with real numbers. The package runs
fixed, read-only functions for this, not model-written code. **The rows and
statistics it reads are sent to the model**, which goes beyond the
metadata-only default, so it is off by default.

```r
agent <- geo_agent_openai(inspect = TRUE)         # R console
# or tick the checkbox in the chat pane's Data sidebar
```

## Use in RStudio

After loading the package, run `geo_chat_window()` or select **Geoverbal Chat
Pane** from RStudio's Addins menu. The chat opens inside RStudio's Viewer pane.
Use the **Data** button in the header to open the project-data sidebar. It
contains the source picker, refresh button, and catalog; close it to return to
the full-width conversation.
Type in the bottom composer and press Enter to send; Shift+Enter adds a new line.
The conversation shows source choices, text answers, proposed code, and results. The **Run
reviewed code** button is available only after a plan is ready. For a text-only
interface, run `geo_chat()` or choose **Geoverbal Console Chat** from Addins.

Model calls and code runs happen in background R processes, so the pane stays
responsive, and **Stop** beside the working indicator cancels either one.
Answers are rendered as Markdown. Each code block has **Copy** and **Open in
editor** buttons. Plots are drawn at high resolution; click one to enlarge it.
An htmlwidget result is shown as a live, interactive map or chart. Warnings
from the code appear above the result.

The conversation is saved in `.geoverbal-runs/conversation.rds` and restored
the next time the pane opens in the same project. **New chat** clears it. Set
`options(geoverbal.save_chat = FALSE)` to turn saving off.

The active RStudio project is the default catalog root; outside a project it
uses the current working directory. You can override the root with
`geo_agent_openai(root = "path/to/data")`. The graphical pane can open
before an API key is set, but planning a request requires the key.

## Deterministic example

The package also retains a tested raster-by-polygon helper independent of AI:

```r
elevation <- terra::rast(system.file("ex/elev.tif", package = "terra"))
districts <- sf::st_read(system.file("ex/lux.shp", package = "terra"), quiet = TRUE)
answer <- mean_raster_by_polygon(elevation, districts,
                                  value_name = "mean_elevation")
print(answer)
plot(answer)
```

Run `source("demo/mean_elevation.R")` from the project root to save example
CSV, GeoJSON, and PNG outputs in `demo/output`.

## Current limits

- Candidate file types are GeoTIFF/VRT/NetCDF rasters, GeoPackage/Shapefile/
  GeoJSON vectors, and CSV/TSV/RDS tables. Live `sf`, `SpatRaster`,
  `SpatVector`, and data-frame objects are cataloged.
- The scan is bounded to 200 candidate files and four folder levels by
  default. Generated output, package libraries, and hidden folders are skipped.
- The graphical interface runs in RStudio's Viewer pane. The Addin occupies
  the R console while it is open, although the pane itself stays responsive.
- Code that ignores an interrupt, for example inside compiled code, is stopped
  by ending the background process, which then restarts and reloads packages.
- A hosted model needs an API key and network access. There is no offline
  language model bundled with this package; a local model through
  `geo_agent_llm("ollama")` needs Ollama installed and running.
- A model can generate invalid code or an analytically wrong answer. Review the
  code and output before relying on it.
