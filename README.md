# General description

# Source code of GeoDS (Geographical DownScaling), a spatial downscaling model adapted to long-term climate studies. The method uses local topographical information to generate fine scale precipiation and near-surface air temperatures data. For the former variable, the downscaling procedure aims to mimic orographic enhancement of precipitation on windward slopes and leeward rain shadow effect. For the latter, the approach relies on an atmospheric lapse rate and solar exposure of surfaces. The full description of the method is available at https://gmd.copernicus.org/articles/19/1075/2026/

# To install the model, run the command : git clone https://github.com/jbbrenner/GeoDS 

# Make sure to have the following libraries installed : netcdf, netcdff and ncio. Replace with your own paths the inc and lib locations in the make.macros file. 

# The model can be used as a standalone version or as a library. To generate the executable for the standalone version, use the following commands : 

# 1) make clean
# 2) make exec
# 3) ./GeoDS.x (to run the executable)

# On the contrary, if you only need the library, run the following commands : 

# 1) make clean
# 2) make geods-static


# Unless you intend to modify the source code, the most important file to consider is the namelist Configuration\_File.nml. This is where you must specify where your inputs (low resolution precipitation, temperature, winds and topography netCDF, high-resolution topography netCDF) are, and where you want the outputs to be stored (high-resolution precipitation and temperature data). The Configuration\_File.nml is also the place where you can modify the model parameters, as described in the publication (see link above). An example of this file is placed in the bin directory, where the GeoDS executable is generated after compilation.

# NOTE that all input data must be on the same high-resolution grid. This involves remapping (e.g. with bilinear interpolation) all coarse fields to the target resolution, as a preprocessing step.   

