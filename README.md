<h1>
  <img src="app/www/logo/logo_header.svg" alt="" height="36" align="texttop">
  CRISPR Screen Explorer
</h1>

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25688221.svg)](https://doi.org/10.5281/zenodo.25688221)

CRISPR Screen Explorer is a web application for looking up genes across published CRISPR screens. It contains the **2,325**
*Homo sapiens* and **240** *Mus musculus* screens of [BioGRID ORCS](https://orcs.thebiogrid.org/) release 2.0.19 and
gene dependency data from **DepMap 26Q3**.

Developed in the [Functional Genomics Lab (Korkmaz Lab)](https://research.ku.edu.tr/korkmazlab/functional-genomics-laboratory/),
Koç University Research Center for Translational Medicine (KUTTAM).

## How to run it

[Docker](https://docs.docker.com/get-docker/) must be installed and running on your machine.

The Docker image contains the application and the 3.2 GB dataset; no further downloads or configuration are needed.
The container requires no network access after startup, and is available for Intel/AMD and Apple silicon.

Start the application:

```bash
docker run --pull always --rm -p 3838:3838 ghcr.io/korkmaz-lab/crispr-screen-explorer:latest
```

Open http://localhost:3838 in a web browser. Stop the application with Ctrl-C.


## Features

- **Gene view.** For a given gene: the number of screens in which it is a hit and in which direction (depleted,
  enriched, or not given), and the papers these screens come from. The hits are also split by experimental setup:
  growth, growth of mutated cells, drug or chemical, infection or toxin, cell co-culture, reporter, and other. These
  seven groups are made for this application from the setup and condition that ORCS gives each screen
  (`config/setup_groups.tsv`). A table of every ORCS screen that lists the gene, with cell line, tissue, setup,
  condition and hit call, can be filtered and downloaded as CSV or Excel; a row opens the screen. For *Homo sapiens*:
  the gene's fitness effect across knockout fitness screens, its DepMap effect across the cell lines that have an ORCS
  screen, and the genes with the most similar and most opposite DepMap effects (Pearson correlation across all 1,361
  DepMap cell lines).
- **Screen view.** For each screen: cell line, library, screen design, condition, analysis method, hit criteria, and
  the number of depleted and enriched hits. The meaning of "depleted" and "enriched" is stated for each screen, with
  its source: the screen design, the published definition of the scoring method, agreement with other ORCS screens
  scored by the same method, the score type (marked as unverified), or not available. When the screen is opened from
  a gene, the gene's result in that screen is shown.
- **Gene tables and plots.** A searchable, filterable gene table for each screen (download as CSV or Excel). A rank
  plot, a volcano plot where the scores allow it, and for *Homo sapiens* the gene's DepMap dependency across the cell
  lines that have an ORCS screen. Plots download as PNG, SVG or PDF. Genes that DepMap classifies as common essential
  can be hidden in *Homo sapiens* screens.
- **Gene lists.** Up to 100 pasted genes are marked in the open screen's plots and table.
- **Upload.** Screens downloaded from the ORCS website (zip or `.txt` files) can be uploaded without modification and
  are displayed in the same way. Uploaded data are kept for the current browser session only and are not stored.

## Repository contents

This repository contains the files used to build the Docker image:

- `app/`: the Shiny application
- `config/`: settings and interface text
- `scripts/`: scripts loaded by the application
- `Dockerfile`, `.dockerignore`

The dataset (BioGRID ORCS 2.0.19 and DepMap 26Q3 in one SQLite file) is not included in this repository. It is
distributed only in the Docker image.

## Data sources and citation

CRISPR Screen Explorer is an independent tool and is not affiliated with or endorsed by BioGRID, BioGRID ORCS or
DepMap.

- BioGRID ORCS (MIT License): cite the original publication of each screen (shown in the application) and
  Stark et al. 2006, [doi:10.1093/nar/gkj109](https://doi.org/10.1093/nar/gkj109).
- DepMap Public 26Q3 (CC BY 4.0): "DepMap, Broad (2026). DepMap Public 26Q3. Dataset. depmap.org".

There is no paper yet. To cite CRISPR Screen Explorer, use [`CITATION.cff`](CITATION.cff) ("Cite this repository" on GitHub) or
the Zenodo record of version 0.5.1, [doi:10.5281/zenodo.25688222](https://doi.org/10.5281/zenodo.25688222). The application's
Citation window lists all sources and the R packages used.

## Licence

GPL-3.0-or-later; see [`LICENSE`](LICENSE). The JavaScript libraries in `app/www/vendor/` are distributed under their
own permissive licences (MIT and others); see [`app/www/vendor/README.md`](app/www/vendor/README.md).

## People

Functional Genomics Lab (Korkmaz Lab), Koç University Research Center for Translational Medicine (KUTTAM):
Assist. Prof. Gozde Korkmaz (principal investigator),
Arda Burak Karagöz (development and analysis).

Contact: akaragoz25@ku.edu.tr
