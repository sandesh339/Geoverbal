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

## Install locally

Use R 4.1 or newer. Open `geoverbal.Rproj` in RStudio, then run:

```r
install.packages(c("callr", "jsonlite", "sf", "terra", "ellmer", "rstudioapi", "shiny"))
install.packages(".", repos = NULL, type = "source")
```

For this development workspace, dependencies and the package are installed in
`.r-lib`. To use that local library in an RStudio session:

```r
.libPaths(c(normalizePath(".r-lib"), .libPaths()))
library(geoverbal)
```

After editing package code, reinstall with
`install.packages(".", repos = NULL, type = "source", lib = ".r-lib")`.

## Connect OpenAI

Create a `.Renviron` file beside `geoverbal.Rproj` with a line like
`OPENAI_API_KEY=your_key_here`, then restart R. This file is excluded from Git
and package builds; do not commit or share it. The model receives your request and
catalog metadata such as file names, columns, coordinate systems, and extents.
The package does not send full raster cells or vector features as part of the
catalog.

```r
library(geoverbal)
agent <- geo_agent_openai()
```

`ellmer` chooses its current default OpenAI model unless you pass `model =`.
You can supply a different model provider with `new_geo_agent(planner = ...)`;
the planner function must return the documented JSON proposal.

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

`run_geo()` writes the proposed code, a result file, a plot when one is drawn,
and a `manifest.json` with source provenance and attempts under
`.geoverbal-runs`. It has a timeout and runs in a separate R process. That
process uses your normal file permissions; it is not a security sandbox.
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

Session objects that are not tables or spatial data (vectors, matrices, lists,
fitted models) are now cataloged as `obj:<name>` with kind `object`, up to 50.

### Optional read-only inspection

If you enable inspection, the model can ask the package to read a few rows and
summary statistics from cataloged sources before it answers. The package runs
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
- The graphical interface runs in RStudio's Viewer pane. Long planning and
  execution steps currently block the pane until they finish. The Addin also
  occupies the R console while it is open.
- The OpenAI connection needs an API key and network access. There is no
  offline language model bundled with this package.
- A model can generate invalid code or an analytically wrong answer. Review the
  code and output before relying on it.
