# agriculture_crops: rules for Claude Code

R `targets` pipeline: crops of German arable land (DLR CropTypes), their
site profiles, models of the crop locations and data-driven strata for the
selection of PLAP-like field sites. Start with `README.md`, the decisions in
`docs/adr/` and the charts in `docs/diagrams/`.

## Commits and patches

- Commit only as `git -c user.name=MN -c user.email=trashmail.mn@posteo.de
  commit`. No Co-Authored-By, Claude-Session or "Generated with" lines, and
  no Claude as author: Claude stays out of the list of contributors.
- Never push. The user applies the patches with `git am` and pushes
  himself. Hand over a commit as a patch: `git format-patch -1
  --start-number <n> -o <scratchpad>`, numbered after the last one sent.
- Commit only what was tested (see Testing).
- `.claude/hooks/check_git.sh` checks each commit (author, attribution,
  paths, special characters, R parse) and blocks git push.

## Confidential and local data

- Share and drive paths only in `definitions.local.yml` (not in git), never
  in code, docs, commit messages, patches or messages. `definitions.yml`
  holds placeholders such as `//fileshare/...`. Do not repeat a path from an
  error message the user pastes.
- The PAPA data (JKI pesticide surveys) are confidential: only the kg/ha per
  crop and the loads of the strata go into results, plots and messages
  (ADR 26). Do not open or copy the raw PAPA files.

## Code

- Special characters in R strings as `\uXXXX` escapes (comments may hold
  them). Check: `grep -nP '[^\x00-\x7F]' R/*.R _targets.R | grep -vP
  '^\S+:\d+:\s*#'`.
- tidyverse style; each step calls `use_context()` first; long-running
  targets get their settings with `pick_settings()`; settings in
  `definitions.yml`, with a comment on each.
- Plots: `theme_maps()` for maps, `theme_charts()` for charts, scico
  palettes, marquee for coloured text, `save_plot()` into the numbered
  folders of `plots/` (ADR 25). Titles say what the plot shows; subtitles
  explain the method in plain words.
- A changed method updates its ADR (or gets a new one), the plot subtitles,
  `README.md` and the charts in `docs/diagrams/` (Mermaid `.mmd`, rendered
  to `.svg`).

## Testing

- The full pipeline runs on the user's machine (data on the share). In a
  cloud session test on a sample: run the changed functions on test data in
  the scratchpad and look at the plots before committing.
- R in the cloud container: `PROJ_DATA=/opt/renv/share/proj
  PROJ_LIB=/opt/renv/share/proj LC_ALL=C.UTF-8 /opt/renv/lib/R/bin/Rscript`
  (without `LC_ALL=C.UTF-8` `definitions.yml` is read incompletely).
- After a run: `results/checks/result_checks.csv` lists the results to look
  at (ADR 27).
