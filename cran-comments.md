## Test environments

- linux: R 4.6.0 (GitHub actions: Ubuntu 24.04.4 LTS)
- macOS: R 4.5.2 (local), R 4.6.0 (macOS-builder: Tahoe 26.2; GitHub actions: Sequoia 15.7.4)
- windows: R 4.6.0 (GitHub actions), R under development (win-builder)

## R CMD check results

There were no ERRORs, WARNINGs, or NOTEs.

## Downstream dependencies

- There are eight (8) downstream dependencies on CRAN: `hal9001`, `haldensify`,
  `cvCovEst`, `crumble`, `nadir`, `transportr`, `PND.heter.cluster`
- There is one downstream dependency on Bioconductor: `scPCA`

## Comments

- This is a minor release fixing warnings and updating the listed maintainer.
- Across all platforms, we are unable to replicate the ATLAS check issue listed
  by CRAN: https://www.stats.ox.ac.uk/pub/bdr/Rblas/ATLAS/origami.out
