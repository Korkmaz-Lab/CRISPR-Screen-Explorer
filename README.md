<h1>
  <img src="app/www/logo/logo_header.svg" alt="" height="36" align="texttop">
  CRISPR Screen Explorer
</h1>

**What did published CRISPR screens find for my gene, and what does each hit mean?** CRISPR Screen Explorer
answers that across the **1,952** *Homo sapiens* and **205** *Mus musculus* screens of
[BioGRID ORCS](https://orcs.thebiogrid.org/) release 2.0.18, with **DepMap 26Q3** for context.

It is a tool for wet-lab scientists, built in the
[Functional Genomics Lab (Korkmaz Lab)](https://research.ku.edu.tr/korkmazlab/functional-genomics-laboratory/) at the
Koç University Research Center for Translational Medicine (KUTTAM).

## How to run it
[Docker](https://docs.docker.com/get-docker/) must be installed and running on your machine.

The image contains the application **and** its 2.8 GB dataset, requiring no additional downloads or configuration.
It runs as an ordinary user (not root), requires no network access after startup, and works on both amd64 and arm64
(Intel or AMD, and Apple silicon).

Run this in a terminal:

```bash
docker run --pull always --rm -p 3838:3838 ghcr.io/korkmaz-lab/crispr-screen-explorer:latest
```

The command checks for the current release each time it starts (this needs the internet), so a machine that ran an
older version gets the new one.
Once started, navigate to http://localhost:3838 in your web browser; stop it with Ctrl-C. To use another port, change the first number:
`-p 8080:3838` serves it at http://localhost:8080.

## What it shows

**Each screen in its own terms.** A screen opens with a plain-language summary: the cell line, library, design and
condition, the analysis method and how the authors called their hits, and how many hits were depleted or enriched.
It also says what "depleted" and "enriched" mean in that screen, and how firm that direction is: from the screen
design, from the scoring method's published definition, from the method's agreement with other ORCS screens, assumed
from the score type (and said to be unchecked), or not given.

**Searchable gene tables and plots.** Every gene of a screen is in a table that can be searched, filtered and
downloaded (CSV or Excel). The plots show the screen's ranking, a volcano plot where the scores allow one, and for
*Homo sapiens* each gene's dependency across the DepMap cell lines that have an ORCS screen. Plots download as PNG, SVG
or PDF. Genes that DepMap finds essential in nearly all cell lines can be hidden from a *Homo sapiens* screen's plots
and gene table, so they do not crowd the results.

**Each gene across all screens.** For any gene, the app lists the screens that called it a hit, with their papers,
and for *Homo sapiens* its fitness effect across the knockout fitness screens.

**Your own screen.** A screen downloaded from the ORCS website can be uploaded unchanged (its zip or `.txt` files) and
is shown the same way, for one browser session only. Nothing is stored after the session ends.

## What is in this repository

The files the image is built from: the Shiny app (`app/`), its settings and wording (`config/`), the scripts it loads
(`scripts/`), the `Dockerfile` and `.dockerignore`. The dataset
(BioGRID ORCS 2.0.18 and DepMap 26Q3 in one SQLite file) is not in the repository; it is distributed only inside the
published image, so the image is the way to run the tool.

## Data sources and citation

CRISPR Screen Explorer is an independent tool. It is not affiliated with or endorsed by BioGRID, BioGRID ORCS or
DepMap.

- BioGRID ORCS (MIT License): please cite the original screen authors, shown with each screen, and
  Stark et al. 2006, [doi:10.1093/nar/gkj109](https://doi.org/10.1093/nar/gkj109).
- DepMap Public 26Q3 (CC BY 4.0): "DepMap, Broad (2026). DepMap Public 26Q3. Dataset. depmap.org".

To cite the tool itself, use [`CITATION.cff`](CITATION.cff) (GitHub's "Cite this repository" button). The app's
"Citation" window lists all of these and the R packages it uses.

## Licence

GPL-3.0-or-later; see [`LICENSE`](LICENSE). The two JavaScript libraries in `app/www/vendor/` keep their own MIT and other
permissive licences ([`app/www/vendor/README.md`](app/www/vendor/README.md)).

## People

Built in the [Functional Genomics Lab (Korkmaz Lab)](https://research.ku.edu.tr/korkmazlab/functional-genomics-laboratory/)
at the Koç University Research Center for Translational Medicine (KUTTAM): Assist. Prof. Gozde Korkmaz (principal
investigator) and Arda Burak Karagöz (development and analysis).

Questions and reports: akaragoz25@ku.edu.tr, or an issue in this repository.
