.SUFFIXES:.f .F .F90 .f90 .o .mod
.SHELL: /bin/sh

lib_netcdff_path =
inc_netcdff_path =
lib_netcdf_path  = /usr/local/install/netcdf-4.3.2p/lib/
inc_netcdf_path  = /usr/local/install/netcdf-4.3.2p/include
lib_ncio_path    = /home/clim01/aquiquet/iLOVECLIM/iLOVECLIM_trunk/ncio/library
inc_ncio_path    = /home/clim01/aquiquet/iLOVECLIM/iLOVECLIM_trunk/ncio/.obj

NCIO_LIB = -L${lib_ncio_path} -lncio
NCDF_LIB = -L${lib_netcdf_path} -lnetcdf -lnetcdff

srcdir:=src
objdir:=inc
exedir:=bin
FC:=ifort

ifeq ($(FC),ifort)
FFLAGS := -O2 -fp-model strict -fimf-use-svml=true -mcmodel=medium -fimf-arch-consistency=true -shared-intel -traceback -I$(objdir)
else ifeq ($(FC),gfortran)
FFLAGS := -O2 -ffp-contract=off -fno-fast-math -mcmodel=medium -fbacktrace -I$(objdir)
endif

FT:= $(FC) $(FFLAGS) -I$(inc_ncio_path) -I$(inc_netcdf_path)
LK:= $(FC) $(FFLAGS)

geods_generic = derived_types.o parametrization.o support_functions.o
geods_topo = wl_gridpoints_selection.o topographic_parameters_computation.o inputs_reading.o
geods_climate = precipitation_downscaling.o temperature_downscaling.o wind_directions_ordering.o
geods_outputs = outputs_writing.o 

geods_generic_o = $(addprefix $(objdir)/, $(geods_generic))
geods_topo_o    = $(addprefix $(objdir)/, $(geods_topo))
geods_climate_o = $(addprefix $(objdir)/, $(geods_climate))
geods_outputs_o = $(addprefix $(objdir)/, $(geods_outputs))

ALL_OBJ = $(geods_generic_o) $(geods_topo_o) $(geods_climate_o) $(geods_outputs_o)

$(objdir)/%.o: $(srcdir)/%.f90
	$(FT) -c $(srcdir)/$*.f90 -o $(objdir)/$*.o -module $(objdir)

geods-static: $(ALL_OBJ)
	ar -cvr $(objdir)/libgeods.a $(ALL_OBJ)
	ranlib $(objdir)/libgeods.a
	@echo " "
	@echo "    $(objdir)/libgeods.a is ready."

exec: geods-static $(objdir)/main.o
	$(FT) -c $(srcdir)/main.f90 -o $(objdir)/main.o -I$(objdir)
	$(LK) $(objdir)/main.o -o $(exedir)/GeoDS.x -L$(objdir) -lgeods $(NCIO_LIB) $(NCDF_LIB) 

clean:
	@rm -f $(objdir)/*.o $(objdir)/*.mod $(objdir)/libgeods.a $(exedir)/GeoDS.x
