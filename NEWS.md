# AlloMate 2.2.0

* First CRAN release.
* New Matrix Builder tab. It builds pedigree (A), genomic (G) and single-step (H) relationship matrices with the AGHmatrix package. The matrix can be downloaded and used in Mate Allocation in place of the pedigree.
* Optimum Contribution Selection no longer uses optiSel. quadprog optimizes the contributions and lpSolve allocates the matings, with a greedy backup when the lpSolve solution cannot be used.
* The mate allocation, kinship and OCS tables can be downloaded as one Excel workbook.
* The tutorial data can be downloaded from the Help page.
* Added an optional random seed for OCS runs.
* Fixed a crash when reading a pedigree with IDs of different lengths.
* Fixed the Excel writer used when openxlsx is not available (e.g. in webR).
