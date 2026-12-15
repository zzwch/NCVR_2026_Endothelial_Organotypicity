## Data Availability

The processed data supporting this study are available on Figshare:

**DOI:** [10.6084/m9.figshare.35331021](https://doi.org/10.6084/m9.figshare.35331021)

The Figshare dataset contains the processed R objects and summary tables used for the endothelial organotypicity analyses, including:

- integrated atlas objects (`atlas.obj.RDS`, `hsa.obj.RDS`, `mcc.obj.RDS`, `mmu.obj.RDS`)
- differential expression results for adult, fetal–adult, and organotypic comparisons (`degs.adult.RDS`, `degs.fetal_adult.RDS`, `degs.fetal_adult.organotypic.RDS`, etc.)
- Gene Ontology enrichment results for organotypic and non-organotypic fetal–adult comparisons (`go.fetal_adult.organotypic.RDS`, `go.fetal_adult.non-organotypic.RDS`)
- pairwise GSEA results and organotypicity scores (`pairwise_gsea.atlas.RDS`, `scores.organotypic.RDS`)

The code in this repository assumes that the `./data` folder contains these files after download from Figshare. Please download the files from the DOI above and place them in `./data` before running the analysis scripts.

**Note on code organization:** The analysis scripts are currently provided as an initial working collection uploaded together for transparency. Readability and structure may vary across scripts, and the code is still being reorganized. The repository will be updated periodically as the code is refined.
