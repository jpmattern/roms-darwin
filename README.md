# ROMS-Darwin

[![DOI](https://zenodo.org/badge/608787703.svg)](https://zenodo.org/badge/latestdoi/608787703)

## Description

ROMS-Darwin is an implementation of the [Darwin ecosystem model](http://darwinproject.mit.edu/) in the Regional Ocean Modeling System ([ROMS](https://www.myroms.org/)).
It permits running Darwin in a regional configuration.
In version 2.0 and beyond, some new Darwin features and improvements are only active when compiling with `DARWIN_FUTURE`; when not activating `DARWIN_FUTURE` ROMS-Darwin dynamics are identical to previous ROMS-Darwin versions.

Version 2.1 ports the [RADIv2](https://darwin3.readthedocs.io/en/latest/phys_pkgs/darwin_sediments.html) sediment-flux metamodel based on the standalone [RADI model](https://github.com/RADI-model) presented in [van der Zant *et al.* (2026)](https://doi.org/10.5194/gmd-19-1965-2026). It can be activated using `DARWIN_RADIV2`.

## Getting started

To get started using ROMS-Darwin, we recommend using the Darwin 6 phytoplankton 4 zooplankton setup, and to follow [these instructions](Darwin/README.md).

## Documentation

As of now, there is no official documentation available for ROMS-Darwin in this repository, and we will attempt to add documentation on demand. If there are specific aspects or components you would like to see documented, please raise a GitHub issue.

## Work in progress / features not yet implemented

Not all features of the original Darwin code are fully implemented (yet), among them are:
* A spectral light model as presented in Dutkiewicz *et al.* (2015).

## License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.
