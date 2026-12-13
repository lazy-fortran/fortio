/* The part of the netCDF-C interface that fortio implements, with netCDF-C's
 * names, signatures and constant values. Link fortio::netcdf_c in place of
 * the netCDF C library. Ids are 0-based and dimension lists in file (C)
 * order. NC_CHUNKED accepts only chunk sizes equal to the variable's
 * dimension lengths; other chunk grids return NC_ENOTBUILT. */
#ifndef FORTIO_NETCDF_H
#define FORTIO_NETCDF_H

#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef int nc_type;

#define NC_NOWRITE 0x0000
#define NC_WRITE 0x0001
#define NC_CLOBBER 0x0000
#define NC_NOCLOBBER 0x0004
#define NC_NETCDF4 0x1000

#define NC_GLOBAL -1
#define NC_UNLIMITED 0L
#define NC_MAX_NAME 256
#define NC_MAX_VAR_DIMS 1024

#define NC_BYTE 1
#define NC_CHAR 2
#define NC_SHORT 3
#define NC_INT 4
#define NC_FLOAT 5
#define NC_DOUBLE 6

#define NC_CHUNKED 0
#define NC_CONTIGUOUS 1

#define NC_NOERR 0
#define NC_EBADID (-33)
#define NC_EEXIST (-35)
#define NC_EINVAL (-36)
#define NC_ENOTATT (-43)
#define NC_EBADTYPE (-45)
#define NC_EBADDIM (-46)
#define NC_ENOTVAR (-49)
#define NC_ERANGE (-60)
#define NC_EIO (-68)
#define NC_ENOGRP (-125)
#define NC_ENOTBUILT (-128)

int nc_open(const char *path, int mode, int *ncidp);
int nc_create(const char *path, int cmode, int *ncidp);
int nc_close(int ncid);
int nc_enddef(int ncid);
int nc_redef(int ncid);

int nc_def_grp(int parent_ncid, const char *name, int *new_ncid);
int nc_inq_ncid(int ncid, const char *name, int *grp_ncid);
int nc_inq_grp_full_ncid(int ncid, const char *full_name, int *grp_ncid);

int nc_def_dim(int ncid, const char *name, size_t len, int *idp);
int nc_inq_dimid(int ncid, const char *name, int *idp);
int nc_inq_dimlen(int ncid, int dimid, size_t *lenp);

int nc_def_var(int ncid, const char *name, nc_type xtype, int ndims,
               const int *dimidsp, int *varidp);
int nc_def_var_chunking(int ncid, int varid, int storage, const size_t *chunksizesp);
int nc_def_var_deflate(int ncid, int varid, int shuffle, int deflate, int deflate_level);
int nc_inq_varid(int ncid, const char *name, int *varidp);
int nc_inq_varndims(int ncid, int varid, int *ndimsp);
int nc_inq_vardimid(int ncid, int varid, int *dimidsp);

int nc_put_att_text(int ncid, int varid, const char *name, size_t len, const char *op);
int nc_put_att_double(int ncid, int varid, const char *name, nc_type xtype, size_t len,
                      const double *op);
int nc_get_att_double(int ncid, int varid, const char *name, double *ip);
int nc_get_att_int(int ncid, int varid, const char *name, int *ip);
int nc_get_att_text(int ncid, int varid, const char *name, char *ip);
int nc_inq_attlen(int ncid, int varid, const char *name, size_t *lenp);

int nc_put_var_double(int ncid, int varid, const double *op);
int nc_get_var_double(int ncid, int varid, double *ip);
int nc_put_var_text(int ncid, int varid, const char *op);
int nc_get_var_text(int ncid, int varid, char *ip);
int nc_get_vara_double(int ncid, int varid, const size_t *startp, const size_t *countp,
                       double *ip);
int nc_get_vara_int(int ncid, int varid, const size_t *startp, const size_t *countp,
                    int *ip);

#ifdef __cplusplus
}
#endif

#endif
