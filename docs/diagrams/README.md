# Method diagrams

Flow charts of the methods, as Mermaid source (`.mmd`) with a rendered SVG
next to each. The numbers in brackets refer to the decision records in
[`../adr/`](../adr/).

| Chart | Diagram | Topic |
|---|---|---|
| 1 | [`crop_maps.mmd`](crop_maps.mmd) | crop ranking, crop change, repeat cultivation and rotation (DLR CropTypes) |
| 2 | [`field_sizes.mmd`](field_sizes.mmd) | field sizes from the Fields of the World field boundaries |
| 3 | [`field_crops.mmd`](field_crops.mmd) | crops of the field polygons, validation and crop diversity |
| 4 | [`specialty_regions.mmd`](specialty_regions.mmd) | regions specialised in one crop (Thünen crop type map) |
| 5 | [`pipeline.mmd`](pipeline.mmd) | the main steps of the targets pipeline and their inputs |
| 6 | [`site_profiles.mmd`](site_profiles.mmd) | sample of arable pixels, site data, site profiles and overview of the crops |
| 7 | [`site_models.mmd`](site_models.mmd) | models of the crop locations (GAM, random forest) and their validation |
| 8 | [`site_strata.mmd`](site_strata.mmd) | strata for the field-site selection, with the pesticide load (PAPA), and the selection of candidate sites |

Node types: data (blue cylinders), method steps (grey boxes), criteria such
as filters and thresholds (yellow hexagons) and results, i.e. plots (green
rounded boxes).

## Datasets

Every dataset in the charts has an ID, so a dataset used in one chart can be
traced to where it comes from.

| ID | Dataset | Origin |
|---|---|---|
| D1 | DLR CropTypes maps v2.1, 10 m, 2017–2025, reprojected to one grid | source data (ADR 1, 23) |
| D2 | Fields of the World, latest edition per state | source data (ADR 7) |
| D3 | Fields of the World, yearly editions (BB, NW), incl. declared crops | source data (ADR 11, 13) |
| D4 | Thünen crop type map 2026 | source data (ADR 15) |
| D5 | Class counts per 500 m cell and year, crop sequence of every pixel | created in chart 1 from D1 (ADR 3) |
| D6 | Field tables per state | created in chart 2 from D2 (ADR 7) |
| D7 | Site table: per sample point the class of every year, site properties and drivers | created in chart 6 from D1 and the site data (ADR 17, 18, 21) |
| D8 | Model results per crop: importance, response curves, out-of-block predictions | created in chart 7 from D7 (ADR 22) |
| D9 | JKI PAPA surveys: active substance per crop, year and group (confidential) | source data (ADR 26) |
| D10 | Strata per scenario and their export for the Quarto map | created in chart 8 from D7, D8 and D9 (ADR 24, 26) |
| D11 | Final strata of the chosen scenario and the candidate hexagons for field sites (`results/selection/`) | created in chart 8 from D10 and the sensitivity (ADR 30, 31) |

The charts use the plot font Noto Sans Display (set in the `config` block
of each file). Where it is not installed, the browser falls back to its
sans-serif font; install it from `cache/fonts/` or Google Fonts for the
intended look. Box sizes are computed with the font available when the
chart is rendered, so render with the font installed.

## Use in Quarto

Quarto renders Mermaid natively; the file can be included as is (the colours
and layout come from the `config` block at the top of each file):

````markdown
```{mermaid}
%%| file: diagrams/crop_maps.mmd
%%| fig-cap: "Crop ranking, crop change, repeat cultivation and rotation"
```
````

The SVGs contain HTML labels, which browsers and Quarto show, but some
graphics programs do not; use the Mermaid source or a PNG export there.

## Rendering

With the Mermaid CLI (`npm install @mermaid-js/mermaid-cli`):

```sh
mmdc -i crop_maps.mmd -o crop_maps.svg -b white
```
