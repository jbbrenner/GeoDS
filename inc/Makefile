.SUFFIXES:.f .F .F90 .f90 .o .mod
.SHELL: /bin/sh

lib_netcdff_path =
inc_netcdff_path =
lib_netcdf_path  = /usr/local/install/netcdf-4.3.2p/lib/
inc_netcdf_path  = /usr/local/install/netcdf-4.3.2p/include
lib_ncio_path    = /home/clim01/aquiquet/iLOVECLIM/iLOVECLIM_trunk/ncio/library
inc_ncio_path    = /home/clim01/aquiquet/iLOVECLIM/iLOVECLIM_trunk/ncio/.obj

LIB_NC = -I$(inc_netcdf_path) -Wl,-rpath=${lib_ncio_path} -L${lib_ncio_path} -lncio
LIB_NCIO = -I$(inc_ncio_path) -Wl,-rpath=${lib_netcdf_path} -L${lib_netcdf_path} -lnetcdf -lnetcdff

srcdir:=/home/users/jbrenner/GeoDS/src
objdir:=/home/users/jbrenner/GeoDS/inc
FC:=ifort
FFLAGS:=-O2 -fp-model strict -fimf-use-svml=true -mcmodel=medium -fimf-arch-consistency=true -shared-intel -traceback -I$(objdir) -qopenmp -module $(objdir)
# options for gfortran : FFLAGS := -O2 -ffp-contract=off -fno-fast-math -mcmodel=medium -fbacktrace -fopenmp -J$(objdir) -I$(objdir)

include geods_includes.mk

geods-static: $(geods_base)
	ar rc $(objdir)/libgeods.a $(geods_base)
	ranlib $(objdir)/libgeods.a
	@echo " "
	@echo "    $(objdir)/libgeods.a is ready."

clean:
	@rm -f $(objdir)/*.o $(objdir)/*.mod $(objdir)/libgeods.a $(objdir)/exec
