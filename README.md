# General description

# Source code of GeoDS (Geographical DownScaling), a spatial downscaling model adapted to long-term climate studies. The method uses local topographical information to generate fine scale precipiation and near-surface air temperatures data. For the former variable, the downscaling procedure aims to mimic orographic enhancement of precipitation on windward slopes and leeward rain shadow effect. For the latter, the approach relies on an atmospheric lapse rate and solar exposure of surfaces. The full description of the method is available at https://gmd.copernicus.org/articles/19/1075/2026/

# The model can be run in a standalone version or as a library

# To install the model, run the command : git clone https://github.com/jbbrenner/GeoDS 

# Make sure to have the following libraries installed : netcdf, netcdff and ncio. Replace with your own paths the the inc and lib locations in the make.macros file. 

# Unless you intend to modify the source code, the most important file to consider is the namelist Configuration\_File.nml. This is where you must specify where your inputs (low resolution precipitation, temperature, winds and topography netCDF, high-resolution topography netCDF) are, and where you want the outputs to be stored (high-resolution precipitation and temperature data). The Configuration\_File.nml is also the place where you can modify the model parameters, as described in the publication (see link above). 

# NOTE that all input data must be on the same high-resolution grid. This involves remapping (e.g. with bilinear interpolation) all coarse fields to the target resolution, as a preprocessing step.   

