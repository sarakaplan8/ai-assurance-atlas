# Who Assures the AI Assurers (public site)

A Quarto website listing AI governance certification schemes, auditor-accreditation routes, registries,
regulatory regimes and individual credentials. Curated by Sara Kaplan.

**Content** lives in `data/*.csv` (the current public snapshot, exported from the private panel repo).
**Look and feel** lives in `theme.scss` (colours and fonts at the top).
**Page components** live in `R/site.R` (cards, sections, chains, glossary).
**Pages** are the `.qmd` files; navigation is in `_quarto.yml`.

## Update the site

```bash
# in the private repo (../ai-assurance-data)
Rscript R/validate.R && Rscript R/export_public.R
# here
quarto preview            # look at it locally
git add -A && git commit -m "Snapshot YYYY-MM-DD" && git push   # GitHub Actions renders and publishes
```

## One-time setup

1. Create a **public** GitHub repo named `ai-assurers-site` and push this folder to `main`.
2. Run `quarto publish gh-pages` once locally. This creates the `gh-pages` branch.
3. In the repo's **Settings > Pages**, set the source to the `gh-pages` branch.
4. After that, every push to `main` re-renders and publishes via `.github/workflows/publish.yml`.
5. (Optional) Add a custom domain in **Settings > Pages**.

R packages needed: `readr`, `dplyr`, `htmltools`, `knitr`, `rmarkdown`.

## Change the design

- Colours and fonts: edit the variables at the top of `theme.scss`.
- Sections and which categories go in them: edit `SECTIONS` in `R/site.R`.
- New category or status: add it to the vocabularies in the private repo's `R/config.R` first.
