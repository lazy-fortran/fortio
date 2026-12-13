/* The netCDF-C interface of fortio, written and read the way C callers do:
 * groups, a nested group that inherits its parent's dimension, chunking and
 * deflate, text and double attributes, a matrix in C order. The written file
 * is checked by netCDF4-python (test/fixtures/verify_netcdf_c_api.py). */
#include <netcdf.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CHECK(call)                                                            \
    do {                                                                       \
        int status_ = (call);                                                  \
        if (status_ != NC_NOERR) {                                             \
            fprintf(stderr, "%s:%d: %s -> %d\n", __FILE__, __LINE__, #call,  \
                    status_);                                                  \
            exit(1);                                                           \
        }                                                                      \
    } while (0)

#define EXPECT(cond)                                                           \
    do {                                                                       \
        if (!(cond)) {                                                         \
            fprintf(stderr, "%s:%d: expected %s\n", __FILE__, __LINE__, #cond); \
            exit(1);                                                           \
        }                                                                      \
    } while (0)

static void write_file(const char *path)
{
    int root, channel, nested, dim, samples, matrix, label_dim, label_var, found, ids[2];
    size_t chunks[2] = {4, 4};
    size_t small[1] = {2};
    double values[4] = {1.0, 2.0, 3.0, 4.0};
    double cov[4][4];
    double first = -1.5, window[2] = {0.25, 0.5};
    int dims[2];

    for (int i = 0; i < 4; ++i)
        for (int j = 0; j < 4; ++j)
            cov[i][j] = 10.0 * i + j;
    CHECK(nc_create(path, NC_NETCDF4 | NC_CLOBBER, &root));
    CHECK(nc_put_att_text(root, NC_GLOBAL, "title", 5, "C api"));
    CHECK(nc_def_grp(root, "channel", &channel));
    CHECK(nc_def_dim(channel, "sample", 4, &dim));
    CHECK(nc_def_var(channel, "samples", NC_DOUBLE, 1, &dim, &samples));
    CHECK(nc_def_var_chunking(channel, samples, NC_CHUNKED, chunks));
    EXPECT(nc_def_var_chunking(channel, samples, NC_CHUNKED, small) == NC_ENOTBUILT);
    CHECK(nc_def_var_deflate(channel, samples, 1, 1, 1));
    CHECK(nc_put_att_double(channel, NC_GLOBAL, "valid_from", NC_DOUBLE, 1, &first));
    CHECK(nc_put_att_double(channel, NC_GLOBAL, "window", NC_DOUBLE, 2, window));
    CHECK(nc_def_dim(channel, "width", 3, &label_dim));
    CHECK(nc_def_var(channel, "label", NC_CHAR, 1, &label_dim, &label_var));
    CHECK(nc_redef(root));
    CHECK(nc_def_grp(channel, "nested", &nested));
    dims[0] = dims[1] = dim;
    CHECK(nc_def_var(nested, "covariance", NC_DOUBLE, 2, dims, &matrix));
    /* Inquiries while writing, as netCDF-C allows them. */
    CHECK(nc_inq_dimid(nested, "sample", &found));
    EXPECT(found == dim);
    CHECK(nc_inq_vardimid(nested, matrix, ids));
    EXPECT(ids[0] == dim && ids[1] == dim);
    CHECK(nc_def_var_chunking(nested, matrix, NC_CHUNKED, chunks));
    CHECK(nc_def_var_deflate(nested, matrix, 1, 1, 1));
    CHECK(nc_put_att_text(nested, NC_GLOBAL, "units", 1, "V"));
    CHECK(nc_enddef(root));
    CHECK(nc_put_var_double(channel, samples, values));
    CHECK(nc_put_var_double(nested, matrix, &cov[0][0]));
    CHECK(nc_put_var_text(channel, label_var, "abc"));
    CHECK(nc_close(root));
}

static void read_file(const char *path)
{
    int root, channel, nested, dim, varid, ndims, dimids[2], missing;
    size_t len;
    double values[4], cov[4][4], window[2];
    char label[3];

    CHECK(nc_open(path, NC_NOWRITE, &root));
    CHECK(nc_inq_ncid(root, "channel", &channel));
    CHECK(nc_inq_ncid(channel, "nested", &nested));
    EXPECT(nc_inq_ncid(root, "nested", &missing) == NC_ENOGRP);
    /* The nested group sees the dimension of its parent. */
    CHECK(nc_inq_dimid(nested, "sample", &dim));
    CHECK(nc_inq_dimlen(nested, dim, &len));
    EXPECT(len == 4);
    EXPECT(nc_inq_varid(root, "samples", &varid) == NC_ENOTVAR);
    CHECK(nc_inq_varid(channel, "samples", &varid));
    CHECK(nc_get_var_double(channel, varid, values));
    EXPECT(values[0] == 1.0 && values[3] == 4.0);
    CHECK(nc_inq_varid(nested, "covariance", &varid));
    CHECK(nc_inq_varndims(nested, varid, &ndims));
    EXPECT(ndims == 2);
    CHECK(nc_inq_vardimid(nested, varid, dimids));
    EXPECT(dimids[0] == dim && dimids[1] == dim);
    CHECK(nc_get_var_double(nested, varid, &cov[0][0]));
    EXPECT(cov[1][2] == 12.0 && cov[2][1] == 21.0);
    CHECK(nc_get_att_double(channel, NC_GLOBAL, "window", window));
    EXPECT(window[0] == 0.25 && window[1] == 0.5);
    EXPECT(nc_get_att_double(channel, NC_GLOBAL, "missing", window) == NC_ENOTATT);
    CHECK(nc_inq_varid(channel, "label", &varid));
    CHECK(nc_get_var_text(channel, varid, label));
    EXPECT(memcmp(label, "abc", 3) == 0);
    CHECK(nc_close(root));
}

/* A file netCDF4-python wrote: hyperslabs, attributes, group by full name. */
static void read_foreign(const char *path)
{
    int root, channel, varid, counts[2], facets[2];
    size_t len, start[2], count[2];
    char label[16];
    double times[2];

    CHECK(nc_open(path, NC_NOWRITE, &root));
    CHECK(nc_inq_grp_full_ncid(root, "/signals/ch1", &channel));
    EXPECT(nc_inq_grp_full_ncid(root, "/signals/none", &varid) == NC_ENOGRP);
    CHECK(nc_inq_attlen(channel, NC_GLOBAL, "label", &len));
    EXPECT(len == 11);
    CHECK(nc_get_att_text(channel, NC_GLOBAL, "label", label));
    EXPECT(memcmp(label, "wall events", 11) == 0);
    CHECK(nc_get_att_int(channel, NC_GLOBAL, "counts", counts));
    EXPECT(counts[0] == 7 && counts[1] == -2);
    CHECK(nc_inq_varid(channel, "time", &varid));
    start[0] = 2;
    count[0] = 2;
    CHECK(nc_get_vara_double(channel, varid, start, count, times));
    EXPECT(times[0] == 2.5 && times[1] == 3.5);
    /* facet[i][j] = 10 (3 i + j); column 1 of events 3 and 4. */
    CHECK(nc_inq_varid(channel, "facet", &varid));
    start[0] = 3;
    start[1] = 1;
    count[0] = 2;
    count[1] = 1;
    CHECK(nc_get_vara_int(channel, varid, start, count, facets));
    EXPECT(facets[0] == 100 && facets[1] == 130);
    start[0] = 4;
    count[0] = 2;
    EXPECT(nc_get_vara_int(channel, varid, start, count, facets) == NC_EINVAL);
    CHECK(nc_close(root));
}

/* A classic (netCDF-3) file through the same functions. */
static void classic_file(const char *path)
{
    int root, dims[2], varid, ndims;
    double values[6] = {1, 2, 3, 4, 5, 6}, back[6];

    CHECK(nc_create(path, NC_CLOBBER, &root));
    CHECK(nc_def_dim(root, "row", 2, &dims[0]));
    CHECK(nc_def_dim(root, "column", 3, &dims[1]));
    CHECK(nc_def_var(root, "table", NC_DOUBLE, 2, dims, &varid));
    CHECK(nc_enddef(root));
    CHECK(nc_put_var_double(root, varid, values));
    CHECK(nc_close(root));
    CHECK(nc_open(path, NC_NOWRITE, &root));
    CHECK(nc_inq_varid(root, "table", &varid));
    CHECK(nc_inq_varndims(root, varid, &ndims));
    EXPECT(ndims == 2);
    CHECK(nc_get_var_double(root, varid, back));
    EXPECT(memcmp(values, back, sizeof values) == 0);
    CHECK(nc_close(root));
}

int main(int argc, char **argv)
{
    char command[2048];
    const char *path = argc > 1 ? argv[1] : "fortio-c-api.nc";

    write_file(path);
    if (argc > 2) {
        snprintf(command, sizeof command, "python3 %s %s", argv[2], path);
        if (system(command) != 0) {
            fprintf(stderr, "netCDF4-python rejects %s\n", path);
            return 1;
        }
    }
    read_file(path);
    if (argc > 4) {
        snprintf(command, sizeof command, "python3 %s %s", argv[4], argv[3]);
        if (system(command) != 0) {
            fprintf(stderr, "netCDF4-python could not write %s\n", argv[3]);
            return 1;
        }
        read_foreign(argv[3]);
    }
    if (argc > 5) classic_file(argv[5]);
    puts("netCDF-C interface: ok");
    return 0;
}
