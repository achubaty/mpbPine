---
title: "mpbPine"
author:
  - "Alex M. Chubaty"
  - "Barry J. Cooke"
  - "Eliot J. B. McIntire"
date: "May 25, 2021"
output:
  html_document:
    keep_md: yes
    toc: true
    toc_depth: 3
    toc_float: true
bibliography:
  - bibliography.bib
editor_options:
  chunk_output_type: console
pkgdown:
  as_is: true
---



# Overview

Download and use proportion pine data, based on provincial forest inventory data and prepared for the updated MPB Risk Assessment [@Bleiker:2019].
These data cover most of the managed boreal forests in Alberta and Saskatchewan.

In the current model, we calculate the number of available jack pine and lodgepole pine trees from the proportion pine for each species, by multiplying by the average stem density of 1125 mature stems per hectare, which is typical for beetle-prone lodgepole pine stands [@Whitehead:2004rz; @Cooke:2017fem].

A more sophisticated estimate of pine stem density for each species is currently under development for future versions of this module.

# Usage


``` r
library(SpaDES.core)

setPaths(modulePath = file.path("../.."))
getPaths() # shows where the 4 relevant paths are

times <- list(start = 0, end = 10)

parameters <- list(
  #.progress = list(type = "text", interval = 1), # for a progress bar
  ## If there are further modules, each can have its own set of parameters:
  #module1 = list(param1 = value1, param2 = value2),
  #module2 = list(param1 = value1, param2 = value2)
)
modules <- list("mpbPine")
objects <- list()
inputs <- list()
outputs <- list()

mySim <- simInit(times = times, params = parameters, modules = modules,
                 objects = objects)

mySimOut <- spades(mySim)
```

# Parameters

Provide a summary of user-visible parameters.


|paramName        |paramClass |default      |min  |max  |paramDesc                                                                                                                                                                                                                                                                                       |cacheKey |
|:----------------|:----------|:------------|:----|:----|:-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|:--------|
|lowMemory        |logical    |FALSE        |NA   |NA   |Should high memory-usage steps be skipped? Useful for running on laptops.                                                                                                                                                                                                                       |TRUE     |
|pineDataYear     |integer    |2005         |1985 |2025 |SCANFI (version 2) year for the pine layers, when pineSource is 'SCANFI': 1985 to 2025, every 5 years.                                                                                                                                                                                          |TRUE     |
|pineMinCover     |numeric    |10           |0    |100  |Percent pine below which a cell counts as no pine (0). SCANFI gives a small cover to most forested cells; the provincial maps start at 10.                                                                                                                                                      |TRUE     |
|pineSource       |character  |provincial   |NA   |NA   |Where the pine map comes from. 'provincial': the Alberta overstorey pine and Saskatchewan jack pine inventories, percent pine within mapped pine stands, NA elsewhere. 'SCANFI': the national SCANFI percent cover of the pineSpToUse species for pineDataYear, summed, in every forested cell. |TRUE     |
|pineSpToUse      |character  |Pinu_con.... |NA   |NA   |The 1 or 2 or 3 species to use as possible host for MPB. There are currently no differentiation by species                                                                                                                                                                                      |TRUE     |
|stemsPerHaAvg    |integer    |1125         |NA   |NA   |The average number of pine stems per ha in the study area. Taken from Whitehead & Russo (2005), Cooke & Carroll (2017)                                                                                                                                                                          |TRUE     |
|sppEquivCol      |character  |Boreal       |NA   |NA   |The column in sim$specieEquivalency data.table to use as a naming convention                                                                                                                                                                                                                    |TRUE     |
|simplifyPines    |logical    |TRUE         |NA   |NA   |A test evaluating whether one of the pines represents > 90% of the abundance. If it does, and this parameter is TRUE, then the two pines will be collapsed into one species, labelled with the dominmant species name.                                                                          |TRUE     |
|.maxMemory       |numeric    |1e+09        |NA   |NA   |Used to set the 'maxmemory' raster option. See '?rasterOptions'.                                                                                                                                                                                                                                |TRUE     |
|.plotInitialTime |numeric    |0            |NA   |NA   |This describes the simulation time at which the first plot event should occur                                                                                                                                                                                                                   |TRUE     |
|.plotInterval    |numeric    |NA           |NA   |NA   |This describes the simulation time interval between plot events                                                                                                                                                                                                                                 |TRUE     |
|.saveInitialTime |numeric    |NA           |NA   |NA   |This describes the simulation time at which the first save event should occur                                                                                                                                                                                                                   |TRUE     |
|.saveInterval    |numeric    |NA           |NA   |NA   |This describes the simulation time interval between save events                                                                                                                                                                                                                                 |TRUE     |
|.tempdir         |character  |             |NA   |NA   |Temporary (scratch) directory to use for transient files (e.g., GIS intermediates).                                                                                                                                                                                                             |TRUE     |
|.useCache        |logical    |FALSE        |NA   |NA   |Should this entire module be run with caching activated?                                                                                                                                                                                                                                        |TRUE     |

# Events

Describe what happens for each event type.

## Plotting

Write what is plotted.

## Saving

Write what is saved.

# Data dependencies

## Input data

How to obtain input data, and a description of the data required by the module.
If `sourceURL` is specified, `downloadData("mpbPine", "..")` may be sufficient.


|objectName    |objectClass     |desc                                                                                                                                                      |sourceURL |
|:-------------|:---------------|:---------------------------------------------------------------------------------------------------------------------------------------------------------|:---------|
|rasterToMatch |RasterLayer     |if not supplied, will default to LandR::prepInputsLCC                                                                                                     |NA        |
|speciesLayers |SpatRaster      |Optional; will take the multiple pine layers and update so it is just one layer if it exists                                                              |NA        |
|sppColors     |character       |A named vector of colors to use for plotting. The names must be in sim$speciesEquivalency[[sim$sppEquivCol]], and should also contain a color for 'Mixed' |NA        |
|sppEquiv      |data.table      |table of species equivalencies. See LandR::sppEquivalencies_CA.                                                                                           |          |
|studyArea     |SpatialPolygons |The study area to which all maps will be cropped and reprojected.                                                                                         |NA        |

## Output data

Description of the module outputs.


|objectName |objectClass |desc                                                        |
|:----------|:-----------|:-----------------------------------------------------------|
|pineDT     |data.table  |Proportion cover etc. by species (lodgepole and jack pine). |
|pineMap    |SpatRaster  |Pine percent cover maps (lodgepole and jack pine).          |

# Links to other modules

Part of the `LandR_MPB` Mountain Pine Beetle Red Top Model, which evaluates short-run potential for MPB establishment, eruption, and spread.

- `mpbClimateData`
- `mpbMassAttacksData`
- `mpbPine`
- `mpbRedTopSpread`

Future linkages include the `LandR` Biomass suite of modules to simulate/forecast forest vegetation dynamics, and the `fireSense` wildfire simulation model.

# References
