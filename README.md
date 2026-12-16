# Spatial Modelling (4EK662)  
# Prostorové modely (4EK462)  


--- 

**Taught by:**  
[Tomas Formanek](https://insis.vse.cz/auth/lide/clovek.pl?id=46723){:target="_blank"}     
Department of Econometrics   
Faculty of Informatics and Statistics  
University of Economics, Prague  


--- 

## Basic information

+ [Course classification](https://formanektomas.github.io/Spatial_Modelling/CourseClassification.html)  

+ [Literature and supporting materials for the course](https://formanektomas.github.io/Spatial_Modelling/LiteratureResources.html)  

## Running the R materials

Open `Spatial_Modelling.Rproj` in RStudio. Shared datasets are in `data/`, and scripts use `here::here()` so their paths resolve from the project root. Install `{here}` once with `install.packages("here")`.

The repository is organized as follows:

| Folder | Content |
|---|---|
| [`presentations/`](presentations) | presentations for the lectures (PDF) |
| [`presentation_codes/`](presentation_codes) | R scripts for presentation slides (figures and R-based examples) |
| [`data/`](data) | data for the R_labs codes (mostly CSV and gpkg files) |
| [`R_labs//`](R_labs) | R labs grouped under `R_labs/Block1/` through `R_labs/Block5/` |

--- 

### Block 1: Geodata: visualization and data wrangling


#### Spatial geometries (sf objects)  

+ Spatial objects, projections (coordinate reference systems), visualization (maps, choropleths)
+ Subsetting spatial data, distances, intersections, buffers, and other geometry-related operations


#### Raster data  

+ Remote sensing: satellite imaging and other raster data (formats, layers)  
+ Raster data wrangling with `{terra}` package  
+ Raster-vector interactions  


#### Materials for Block 1  

+ [Download presentation slides for Block 1](https://github.com/formanektomas/Spatial_Modelling/raw/restructure-r-project/presentations/Block1.pdf)
+ [Browse and download Block 1 R labs](https://github.com/formanektomas/Spatial_Modelling/tree/restructure-r-project/R_labs/Block1)


#### Readings for Block 1 

+ [Lovelace et al.: Geocomputation with R, chapters 2 - 9](https://r.geocompx.org/index.html){:target="_blank"}   
+ [Moraga: Spatial Statistics for Data Science, chapters 1 - 6](https://www.paulamoraga.com/book-spatial/){:target="_blank"}   
  
--- 


### Block 2: Geostatistics

+ Descriptive statistics: stochastic spatial processes, covariogram, and (semi)variograms
+ Neighbors and spatial dependence
+ Spatial clustering and local indicators of spatial association (LISA)
+ Spatial interpolation and kriging


#### Materials for Block 2

+ [Download presentation slides for Block 2](https://github.com/formanektomas/Spatial_Modelling/raw/restructure-r-project/presentations/Block2.pdf)
+ [Browse and download Block 2 R labs](https://github.com/formanektomas/Spatial_Modelling/tree/restructure-r-project/R_labs/Block2)

---

### Block 3: Point pattern analysis

+ Spatial point processes and spatial point patterns, including marked patterns
+ First- and second-order properties of a spatial point process
+ Tests and estimation for spatial point processes

#### Materials for Block 3

+ [Download presentation slides for Block 3](https://github.com/formanektomas/Spatial_Modelling/raw/restructure-r-project/presentations/Block3.pdf)
+ [Browse and download Block 3 R labs](https://github.com/formanektomas/Spatial_Modelling/tree/restructure-r-project/R_labs/Block3)

---

### Block 4: Spatial networks & urbanistics (space syntax analysis)

#### Graph representations of spatial data

+ Creating map-based graphs (connectivity and distance-based)
+ Centrality indices: node and edge importance
+ Transportation and urbanistic applications, including space syntax analysis


#### Materials for Block 4  

+ [Download presentation slides for Block 4](https://github.com/formanektomas/Spatial_Modelling/raw/restructure-r-project/presentations/Block4.pdf)
+ [Browse and download Block 4 R labs](https://github.com/formanektomas/Spatial_Modelling/tree/restructure-r-project/R_labs/Block4)

#### Case studies and applications

+ [Ecology](https://r.geocompx.org/eco){:target="_blank"}
+ [Spatial networks in R](https://r-spatial.org/r/2019/09/26/spatial-networks.html){:target="_blank"}

--- 

### Block 5: Spatial regression models and econometric methods

+ Cross-sectional spatial models, marginal effects, and diagnostics
+ Moran's eigenvector maps and geographically weighted regression (GWR)
+ Spatial models for limited dependent variables
+ Spatio-temporal and spatial panel models


#### Materials for Block 5  

+ [Download presentation slides for Block 5](https://github.com/formanektomas/Spatial_Modelling/raw/restructure-r-project/presentations/Block5.pdf)
+ [Browse and download Block 5 R labs](https://github.com/formanektomas/Spatial_Modelling/tree/restructure-r-project/R_labs/Block5)


#### Case studies and applications

+ [Spatial regression models](https://ruettenauer.github.io/SICSS-Spatial/SICSS-spatial_part2.html#Spatial_Regression_Models){:target="_blank"}
+ [Spatio-temporal spatial regression](https://ruettenauer.github.io/Geodata_Spatial_Regression/09_spatiotemporal.html){:target="_blank"}
+ [Geographically weighted regression](https://rpubs.com/quarcs-lab/tutorial-gwr1){:target="_blank"}

--- 

### Additional case studies and applications

+ [Transportation](https://r.geocompx.org/transport){:target="_blank"}
+ [Geomarketing](https://r.geocompx.org/location){:target="_blank"}
+ [Ecology](https://r.geocompx.org/eco){:target="_blank"}   


[Homepage](https://formanektomas.github.io/Spatial_Modelling/){:target="_blank"}
