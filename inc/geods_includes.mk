$(objdir)/%.o $(objdir)/%.mod: $(srcdir)/%.f90
	#$(FC) $(FFLAGS) -c -I$(inc_ncio_path) -I$(inc_netcdf_path) -o $@ $<
	$(FC) $(FFLAGS) -c $(LIB_NCIO) $(LIB_NC) -o $(objdir)/$*.o $<

$(objdir)/parametrization.o: $(objdir)/derived_types.o $(objdir)/derived_types.mod
$(objdir)/support_functions.o: $(objdir)/parametrization.o $(objdir)/parametrization.mod
$(objdir)/inputs_reading.o: $(objdir)/parametrization.mod $(objdir)/parametrization.o $(objdir)/support_functions.mod $(objdir)/support_functions.o
$(objdir)/wl_gridpoints_selection.o:$(objdir)/parametrization.mod $(objdir)/parametrization.o $(objdir)/support_functions.mod $(objdir)/support_functions.o
$(objdir)/wind_directions_ordering.o:$(objdir)/parametrization.mod $(objdir)/parametrization.o
$(objdir)/precipitation_downscaling.o:$(objdir)/parametrization.mod $(objdir)/parametrization.o
$(objdir)/topographic_parameters_computation.o:$(objdir)/wl_gridpoints_selection.o $(objdir)/wl_gridpoints_selection.mod $(objdir)/parametrization.mod $(objdir)/parametrization.o $(objdir)/support_functions.mod $(objdir)/support_functions.o
$(objdir)/temperature_downscaling.o: $(objdir)/topographic_parameters_computation.o $(objdir)/topographic_parameters_computation.mod $(objdir)/parametrization.mod $(objdir)/parametrization.o
$(objdir)/outputs_writing.o: $(objdir)/parametrization.mod $(objdir)/parametrization.o $(objdir)/support_functions.mod $(objdir)/support_functions.o $(objdir)/precipitation_downscaling.o $(objdir)/precipitation_downscaling.mod $(objdir)/temperature_downscaling.o $(objdir)/temperature_downscaling.mod
$(objdir)/main.o: $(objdir)/wind_directions_ordering.o $(objdir)/wind_directions_ordering.mod $(objdir)/outputs_writing.o $(objdir)/outputs_writing.mod $(objdir)/inputs_reading.o $(objdir)/inputs_reading.mod $(objdir)/parametrization.o $(objdir)/parametrization.mod  $(objdir)/topographic_parameters_computation.o $(objdir)/topographic_parameters_computation.mod

geods_base:= $(objdir)/derived_types.o $(objdir)/parametrization.o $(objdir)/support_functions.o $(objdir)/inputs_reading.o $(objdir)/wl_gridpoints_selection.o $(objdir)/wind_directions_ordering.o $(objdir)/precipitation_downscaling.o $(objdir)/topographic_parameters_computation.o $(objdir)/temperature_downscaling.o $(objdir)/outputs_writing.o


exec: $(objdir)/main.o $(objdir)/parametrization.o $(objdir)/derived_types.o $(objdir)/support_functions.o $(objdir)/inputs_reading.o $(objdir)/wl_gridpoints_selection.o $(objdir)/wind_directions_ordering.o $(objdir)/precipitation_downscaling.o $(objdir)/topographic_parameters_computation.o $(objdir)/temperature_downscaling.o $(objdir)/outputs_writing.o
	$(FC) -qopenmp -o GeoDS.x $(objdir)/main.o $(objdir)/parametrization.o $(objdir)/derived_types.o $(objdir)/support_functions.o $(objdir)/inputs_reading.o $(objdir)/wl_gridpoints_selection.o $(objdir)/wind_directions_ordering.o $(objdir)/precipitation_downscaling.o $(objdir)/topographic_parameters_computation.o $(objdir)/temperature_downscaling.o $(objdir)/outputs_writing.o -Wl,-rpath=${lib_ncio_path} -L${lib_ncio_path} -lncio -Wl,-rpath=${lib_netcdf_path} -L${lib_netcdf_path} -lnetcdf -lnetcdff 
