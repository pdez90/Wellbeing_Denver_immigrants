# Explorer

Interactive companion to "Neighborhood Built Environments, Subjective Well-Being,
and Neighborhood Social Connectedness among Immigrants in Metropolitan Denver,
Colorado". It shows the two parallel sets of models (subjective well-being and
neighborhood social connectedness), the specification variants, the robustness
checks, the descriptive tables and a map.

## What it reads

Only aggregate outputs of the analysis code, listed in `data/MANIFEST.md`:
coefficient tables, model fit, descriptive tables, and census geography. No
respondent row is loaded. Respondents appear on the map only as counts per census
tract in four classes (1-2, 3-5, 6-10, more than 10); the other map layers are
public area-level measures drawn for every tract or block group of the six study
counties.

## Rebuilding

From the repository root, after scripts 08 to 15 have run:

```bash
WELLBEING_DIR=/path/to/data Rscript app/prepare_app_data.R
Rscript -e 'shiny::runApp("app", launch.browser = TRUE)'        # preview
Rscript -e 'rsconnect::writeManifest(appDir = "app", appPrimaryDoc = "app.R")'
```

`prepare_app_data.R` empties `app/data` and `app/www` and fills them again, then
checks every table it wrote for respondent-level columns and stops if it finds
one. `manifest.json` lists the files and package versions a Posit Connect
deployment uses.
