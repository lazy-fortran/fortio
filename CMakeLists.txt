cmake_minimum_required(VERSION 3.20)
project(fortio VERSION 0.3.0 LANGUAGES C Fortran)

# PROJECT_IS_TOP_LEVEL was added in CMake 3.21.
if(NOT DEFINED PROJECT_IS_TOP_LEVEL)
    set(PROJECT_IS_TOP_LEVEL OFF)
    if(CMAKE_SOURCE_DIR STREQUAL PROJECT_SOURCE_DIR)
        set(PROJECT_IS_TOP_LEVEL ON)
    endif()
endif()
include(GNUInstallDirs)
include(CMakePackageConfigHelpers)
option(FORTIO_BUILD_BENCHMARKS "Build comparisons against system NetCDF/HDF5" OFF)
option(FORTIO_BUILD_TESTING "Build fortio tests" ${PROJECT_IS_TOP_LEVEL})
option(FORTIO_INSTALL "Install fortio targets and package files" ${PROJECT_IS_TOP_LEVEL})

# Consumers get fortio's tests only on request: -DFORTIO_BUILD_TESTING=ON plus
# include(CTest) in the consumer.
if(PROJECT_IS_TOP_LEVEL)
    include(CTest)
endif()
if(FORTIO_BUILD_TESTING AND NOT BUILD_TESTING)
    message(STATUS "FORTIO_BUILD_TESTING is ON, but BUILD_TESTING is OFF; "
        "fortio tests will not be built.")
    set(FORTIO_BUILD_TESTING OFF)
endif()
if(FORTIO_BUILD_TESTING)
    enable_testing()
endif()

if(CMAKE_Fortran_COMPILER_ID MATCHES "NVHPC|PGI")
    # nvfortran reads a backslash in a string as an escape unless told otherwise.
    add_compile_options($<$<COMPILE_LANGUAGE:Fortran>:-Mbackslash>)
endif()

# Standard allocatable assignment, which some consumers, libneo among them, switch
# off for the whole project, and local variables of its own for every concurrent call.
function(fortio_language_options target)
    if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
        target_compile_options(${target} PRIVATE
            $<$<COMPILE_LANGUAGE:Fortran>:-frealloc-lhs -frecursive>)
    elseif(CMAKE_Fortran_COMPILER_ID MATCHES "NVHPC|PGI")
        target_compile_options(${target} PRIVATE $<$<COMPILE_LANGUAGE:Fortran>:-Mrecursive>)
    endif()
endfunction()

# fortstd: files, memory maps and threads. Pinned to the revision in fpm.toml.
include(FetchContent)
find_package(fortstd CONFIG QUIET)
if(NOT fortstd_FOUND AND NOT TARGET fortstd)
    if(NOT DEFINED FORTSTD_INSTALL)
        set(FORTSTD_INSTALL "${FORTIO_INSTALL}")
    endif()
    if(NOT DEFINED FORTSTD_BUILD_TESTS)
        set(FORTSTD_BUILD_TESTS OFF)
    endif()
    FetchContent_Declare(fortstd
        GIT_REPOSITORY https://github.com/lazy-fortran/fortstd.git
        GIT_TAG 24708b47ec0039780f0124eebf9f0264a169d130
        GIT_SHALLOW FALSE
    )
    FetchContent_MakeAvailable(fortstd)
    fortio_language_options(fortstd)
endif()

# fortzip: Deflate and ZIP checksums. It has no CMake build of its own, so the
# subdirectory without a CMakeLists.txt only makes its sources available.
if(NOT TARGET fortzip)
    FetchContent_Declare(fortzip
        GIT_REPOSITORY https://github.com/lazy-fortran/fortzip.git
        GIT_TAG afb5e2454cfc8810fcd5f9437928fb54b84c4e69
        GIT_SHALLOW FALSE
        SOURCE_SUBDIR test
    )
    FetchContent_MakeAvailable(fortzip)
    file(GLOB FORTZIP_SOURCES "${fortzip_SOURCE_DIR}/src/*.f90")
    add_library(fortzip ${FORTZIP_SOURCES})
    fortio_language_options(fortzip)
    set_target_properties(fortzip PROPERTIES
        Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules"
        POSITION_INDEPENDENT_CODE ON
    )
    target_include_directories(fortzip PUBLIC
        "$<BUILD_INTERFACE:${CMAKE_CURRENT_BINARY_DIR}/modules>"
        "$<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>"
    )
    set(FORTIO_OWN_FORTZIP fortzip)
endif()

add_library(fortio
    src/fortio_locks.c
    src/fortio_locks.f90
    src/fortio_status.f90
    src/fortio_string.f90
    src/fortio_xml.f90
    src/fortio_checksum.f90
    src/fortio_compression.f90
    src/fortio_shuffle.f90
    src/fortio_box.f90
    src/fortio_byte_order.f90
    src/fortio_chunks.f90
    src/fortio_storage.f90
    src/fortio_bytes.f90
    src/fortio_netcdf_classic.f90
    src/fortio_netcdf_writer.f90
    src/fortio_h5read.f90
    src/fortio_h5write.f90
    src/fortio_hdf5_reader.f90
    src/fortio_zip.f90
    src/fortio.f90
    src/hdf5_tools.f90
    src/h5lt.f90
    src/hdf5_tools_f2003.f90
    src/netcdf.f90
)
add_library(fortio::fortio ALIAS fortio)

# The netCDF-C functions C callers need (include/netcdf.h), implemented on
# fortio. A separate library, so that only programs that want the nc_* names
# get them.
add_library(fortio_netcdf_c capi/fortio_netcdf_c.f90)
add_library(fortio::netcdf_c ALIAS fortio_netcdf_c)
target_link_libraries(fortio_netcdf_c PUBLIC fortio)
set_target_properties(fortio_netcdf_c PROPERTIES
    Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules"
    EXPORT_NAME netcdf_c
)
# CDL to NetCDF-4 for text-based example inputs, the subset of ncgen -4.
add_executable(fortio_ncgen app/fortio_ncgen.f90)
target_link_libraries(fortio_ncgen PRIVATE fortio)

target_include_directories(fortio_netcdf_c PUBLIC
    "$<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/include>"
    "$<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>"
)
target_link_libraries(fortio PUBLIC fortstd::fortstd fortzip pthread)
set_target_properties(fortio PROPERTIES
    Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules"
)
target_include_directories(fortio PUBLIC
    "$<BUILD_INTERFACE:${CMAKE_CURRENT_BINARY_DIR}/modules>"
    "$<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>"
)
fortio_language_options(fortio)

if(FORTIO_BUILD_BENCHMARKS)
    find_package(OpenMP REQUIRED COMPONENTS Fortran)
    find_program(NF_CONFIG nf-config REQUIRED)
    execute_process(COMMAND "${NF_CONFIG}" --includedir
        OUTPUT_VARIABLE NETCDFF_INCLUDE_DIR OUTPUT_STRIP_TRAILING_WHITESPACE
        COMMAND_ERROR_IS_FATAL ANY)
    execute_process(COMMAND "${NF_CONFIG}" --flibs
        OUTPUT_VARIABLE NETCDFF_LINK_FLAGS OUTPUT_STRIP_TRAILING_WHITESPACE
        COMMAND_ERROR_IS_FATAL ANY)
    separate_arguments(NETCDFF_LINK_FLAGS NATIVE_COMMAND "${NETCDFF_LINK_FLAGS}")

    add_executable(benchmark_fortio_netcdf benchmark/netcdf_roundtrip.f90)
    target_link_libraries(benchmark_fortio_netcdf PRIVATE fortio)

    add_executable(benchmark_native_netcdf benchmark/netcdf_roundtrip.f90)
    target_include_directories(benchmark_native_netcdf PRIVATE "${NETCDFF_INCLUDE_DIR}")
    target_link_libraries(benchmark_native_netcdf PRIVATE ${NETCDFF_LINK_FLAGS})

    add_executable(benchmark_fortio_netcdf4_deflate
        benchmark/netcdf4_deflate_roundtrip.f90)
    target_link_libraries(benchmark_fortio_netcdf4_deflate PRIVATE fortio)

    add_executable(benchmark_native_netcdf4_deflate
        benchmark/netcdf4_deflate_roundtrip.f90)
    target_include_directories(benchmark_native_netcdf4_deflate
        PRIVATE "${NETCDFF_INCLUDE_DIR}")
    target_link_libraries(benchmark_native_netcdf4_deflate
        PRIVATE ${NETCDFF_LINK_FLAGS})

    add_executable(benchmark_fortio_operations benchmark/netcdf_operations.f90)
    target_link_libraries(benchmark_fortio_operations PRIVATE fortio)

    add_executable(benchmark_native_operations benchmark/netcdf_operations.f90)
    target_include_directories(benchmark_native_operations
        PRIVATE "${NETCDFF_INCLUDE_DIR}")
    target_link_libraries(benchmark_native_operations PRIVATE ${NETCDFF_LINK_FLAGS})

    add_executable(benchmark_fortio_netcdf4_threaded
        benchmark/netcdf4_threaded.f90)
    target_link_libraries(benchmark_fortio_netcdf4_threaded
        PRIVATE fortio OpenMP::OpenMP_Fortran)

    # The CMake package of a parallel HDF5 links MPI::MPI_C.
    find_package(MPI COMPONENTS C QUIET)
    find_package(HDF5 COMPONENTS Fortran REQUIRED)
    add_executable(benchmark_fortio_hdf5 benchmark/hdf5_roundtrip_fortio.f90)
    target_link_libraries(benchmark_fortio_hdf5 PRIVATE fortio)

    add_executable(benchmark_native_hdf5 benchmark/hdf5_roundtrip_native.f90)
    target_include_directories(benchmark_native_hdf5 PRIVATE ${HDF5_Fortran_INCLUDE_DIRS})
    target_link_libraries(benchmark_native_hdf5 PRIVATE ${HDF5_Fortran_LIBRARIES})

    add_executable(benchmark_fortio_hdf5_append benchmark/hdf5_append_fortio.f90)
    target_link_libraries(benchmark_fortio_hdf5_append PRIVATE fortio)

    add_executable(benchmark_native_hdf5_append benchmark/hdf5_append_native.f90)
    target_include_directories(benchmark_native_hdf5_append PRIVATE ${HDF5_Fortran_INCLUDE_DIRS})
    target_link_libraries(benchmark_native_hdf5_append PRIVATE ${HDF5_Fortran_LIBRARIES})
endif()

if(FORTIO_BUILD_TESTING)
    find_package(OpenMP REQUIRED COMPONENTS Fortran)
    add_executable(test_checksum test/test_checksum.f90)
    target_link_libraries(test_checksum PRIVATE fortio)
    add_test(NAME checksum COMMAND test_checksum)

    add_executable(test_deflate test/test_deflate.f90)
    target_link_libraries(test_deflate PRIVATE fortio)
    add_test(NAME deflate COMMAND test_deflate
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-zlib.bin"
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-zlib.raw"
        "${CMAKE_CURRENT_BINARY_DIR}/oracle-zlib.bin"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/compression_oracle.py")

    add_executable(test_zip test/test_zip.f90)
    target_link_libraries(test_zip PRIVATE fortio)
    add_test(NAME zip COMMAND test_zip
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-test.zip"
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-source.bin"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_zip.py")

    add_executable(test_string test/test_string.f90)
    target_link_libraries(test_string PRIVATE fortio)
    add_test(NAME string COMMAND test_string)

    if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
        add_test(NAME ieee_scope COMMAND
            "${CMAKE_CURRENT_SOURCE_DIR}/test/test_ieee_scope.sh"
            "${CMAKE_Fortran_COMPILER}" "${CMAKE_CURRENT_BINARY_DIR}/modules"
            "${CMAKE_CURRENT_BINARY_DIR}/ieee_scope")
    endif()

    add_executable(test_h5read test/test_h5read.f90)
    target_link_libraries(test_h5read PRIVATE fortio)
    add_test(NAME h5read COMMAND test_h5read
        "${CMAKE_CURRENT_BINARY_DIR}/h5read"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/h5read_oracle.py")

    add_executable(test_h5write test/test_h5write.f90)
    target_link_libraries(test_h5write PRIVATE fortio)
    add_test(NAME h5write COMMAND test_h5write
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-h5write.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/h5write_oracle.py")

    add_executable(test_xml test/test_xml.f90)
    target_link_libraries(test_xml PRIVATE fortio)
    add_test(NAME xml COMMAND test_xml
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-xml.xml"
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-xml.events"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/xml_oracle.py")

    add_executable(test_bytes test/test_bytes.f90)
    target_link_libraries(test_bytes PRIVATE fortio)
    add_test(NAME bytes COMMAND test_bytes)

    if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
        add_executable(test_hdf5_close_writes test/test_hdf5_close_writes.f90
            test/pwrite_counter.c)
        target_compile_definitions(test_hdf5_close_writes PRIVATE
            FORTIO_PWRITE_COUNTER_TEST)
        target_link_libraries(test_hdf5_close_writes PRIVATE fortio)
        target_link_options(test_hdf5_close_writes PRIVATE "-Wl,--wrap=pwrite")
        add_test(NAME hdf5_close_writes COMMAND test_hdf5_close_writes
            "${CMAKE_CURRENT_BINARY_DIR}/hdf5-close-writes.h5")
    endif()

    add_executable(test_classic_read test/test_classic_read.f90)
    target_link_libraries(test_classic_read PRIVATE fortio)
    add_test(NAME classic_read COMMAND test_classic_read
        "${CMAKE_CURRENT_BINARY_DIR}/oracle.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/oracle.cdl")

    add_executable(test_netcdf_metadata test/test_netcdf_metadata.f90)
    target_link_libraries(test_netcdf_metadata PRIVATE fortio)
    add_test(NAME netcdf_metadata COMMAND test_netcdf_metadata
        "${CMAKE_CURRENT_BINARY_DIR}/metadata-oracle.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/oracle.cdl")

    add_executable(test_netcdf4_slot_reuse test/test_netcdf4_slot_reuse.f90)
    target_link_libraries(test_netcdf4_slot_reuse PRIVATE fortio)
    add_test(NAME netcdf4_slot_reuse COMMAND test_netcdf4_slot_reuse
        "${CMAKE_CURRENT_BINARY_DIR}/slot-reuse-plain.h5"
        "${CMAKE_CURRENT_BINARY_DIR}/slot-reuse-netcdf4.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/netcdf4-oracle.cdl")
    add_executable(test_netcdf4_read test/test_netcdf4_read.f90)
    target_link_libraries(test_netcdf4_read PRIVATE fortio)
    add_test(NAME netcdf4_read COMMAND test_netcdf4_read
        "${CMAKE_CURRENT_BINARY_DIR}/netcdf4-oracle.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/netcdf4-oracle.cdl")

    add_executable(test_dense_attribute test/test_dense_attribute.f90)
    target_link_libraries(test_dense_attribute PRIVATE fortio)
    add_test(NAME dense_attribute COMMAND test_dense_attribute
        "${CMAKE_CURRENT_BINARY_DIR}/dense-attribute-oracle.h5"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/make_hdf5_oracle.py")

    add_executable(test_netcdf_attributes test/test_netcdf_attributes.f90)
    target_link_libraries(test_netcdf_attributes PRIVATE fortio)
    add_test(NAME netcdf_attributes COMMAND test_netcdf_attributes
        "${CMAKE_CURRENT_BINARY_DIR}/attribute-oracle.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/oracle.cdl")

    add_executable(test_netcdf_hyperslab test/test_netcdf_hyperslab.f90)
    target_link_libraries(test_netcdf_hyperslab PRIVATE fortio)
    add_test(NAME netcdf_hyperslab COMMAND test_netcdf_hyperslab
        "${CMAKE_CURRENT_BINARY_DIR}/hyperslab-oracle.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/oracle.cdl")

    add_executable(test_netcdf_write test/test_netcdf_write.f90)
    target_link_libraries(test_netcdf_write PRIVATE fortio)
    add_test(NAME netcdf_write COMMAND test_netcdf_write
        "${CMAKE_CURRENT_BINARY_DIR}/write.nc"
        "${CMAKE_CURRENT_BINARY_DIR}/write-classic.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_netcdf_write.py")

    add_executable(test_hdf5_change test/test_hdf5_change.f90)
    target_link_libraries(test_hdf5_change PRIVATE fortio)
    add_test(NAME hdf5_change COMMAND test_hdf5_change
        "${CMAKE_CURRENT_BINARY_DIR}/change"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/hdf5_change.py")

    add_executable(test_netcdf4_large_header test/test_netcdf4_large_header.f90)
    target_link_libraries(test_netcdf4_large_header PRIVATE fortio)
    add_test(NAME netcdf4_large_header COMMAND test_netcdf4_large_header
        "${CMAKE_CURRENT_BINARY_DIR}/large-header.nc")

    add_executable(test_netcdf4_many_variables test/test_netcdf4_many_variables.f90)
    target_link_libraries(test_netcdf4_many_variables PRIVATE fortio)
    add_test(NAME netcdf4_many_variables COMMAND test_netcdf4_many_variables
        "${CMAKE_CURRENT_BINARY_DIR}/many-variables.nc")

    add_executable(test_netcdf_characters test/test_netcdf_characters.f90)
    target_link_libraries(test_netcdf_characters PRIVATE fortio)
    add_test(NAME netcdf_characters COMMAND test_netcdf_characters
        "${CMAKE_CURRENT_BINARY_DIR}/character-oracle.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/oracle.cdl")

    add_executable(test_netcdf_control test/test_netcdf_control.f90)
    target_link_libraries(test_netcdf_control PRIVATE fortio)
    add_test(NAME netcdf_control COMMAND test_netcdf_control)
    add_test(NAME netcdf_control_oracle COMMAND ncdump -v after_redef control.nc)
    set_tests_properties(netcdf_control_oracle PROPERTIES DEPENDS netcdf_control)
    add_test(NAME netcdf_control_reuse_oracle
        COMMAND ncdump -v second_write,later_write control-second.nc)
    set_tests_properties(netcdf_control_reuse_oracle PROPERTIES DEPENDS netcdf_control)

    add_executable(test_classic_write_oracle test/test_classic_write_oracle.f90)
    target_link_libraries(test_classic_write_oracle PRIVATE fortio)
    add_test(NAME classic_write COMMAND test_classic_write_oracle
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-written.nc")
    add_test(NAME classic_write_oracle
        COMMAND ncdump -v scalar,x_values,matrix
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-written.nc")
    set_tests_properties(classic_write_oracle PROPERTIES DEPENDS classic_write)

    add_executable(test_netcdf_rabe_compat test/test_netcdf_rabe_compat.f90)
    target_link_libraries(test_netcdf_rabe_compat PRIVATE fortio)
    add_test(NAME netcdf_rabe_compat COMMAND test_netcdf_rabe_compat
        "${CMAKE_CURRENT_BINARY_DIR}/rabe-compat.nc")
    add_test(NAME netcdf_rabe_compat_oracle
        COMMAND ncdump "${CMAKE_CURRENT_BINARY_DIR}/rabe-compat.nc")
    set_tests_properties(netcdf_rabe_compat_oracle PROPERTIES
        DEPENDS netcdf_rabe_compat
        PASS_REGULAR_EXPRESSION
        "description = \"padded description\" ;")

    add_executable(test_hdf5_filtered_read test/test_hdf5_filtered_read.f90)
    target_link_libraries(test_hdf5_filtered_read PRIVATE fortio)
    add_test(NAME hdf5_filtered_read COMMAND test_hdf5_filtered_read
        "${CMAKE_CURRENT_BINARY_DIR}/filtered-oracle"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/make_hdf5_filtered_oracle.py")

    add_executable(test_netcdf_types test/test_netcdf_types.f90)
    target_link_libraries(test_netcdf_types PRIVATE fortio)
    add_test(NAME netcdf_types COMMAND test_netcdf_types
        "${CMAKE_CURRENT_BINARY_DIR}/types"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures")

    add_executable(test_hdf5_boxes test/test_hdf5_boxes.f90)
    target_link_libraries(test_hdf5_boxes PRIVATE fortio)
    add_test(NAME hdf5_boxes COMMAND test_hdf5_boxes
        "${CMAKE_CURRENT_BINARY_DIR}/hdf5-boxes"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/make_hdf5_boxes.py")

    add_executable(test_hdf5_read test/test_hdf5_read.f90)
    target_link_libraries(test_hdf5_read PRIVATE fortio)
    add_test(NAME hdf5_read COMMAND test_hdf5_read
        "${CMAKE_CURRENT_BINARY_DIR}/oracle.h5"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/make_hdf5_oracle.py")

    add_executable(test_hdf5_legacy_neo2 test/test_hdf5_legacy_neo2.f90)
    target_link_libraries(test_hdf5_legacy_neo2 PRIVATE fortio)
    add_test(NAME hdf5_legacy_neo2 COMMAND test_hdf5_legacy_neo2
        "${CMAKE_CURRENT_BINARY_DIR}/legacy-neo2.h5"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/make_hdf5_legacy_neo2.py")

    add_executable(test_hdf5_tools_read test/test_hdf5_tools_read.f90)
    target_link_libraries(test_hdf5_tools_read PRIVATE fortio)
    add_test(NAME hdf5_tools_read COMMAND test_hdf5_tools_read
        "${CMAKE_CURRENT_BINARY_DIR}/hdf5-tools-oracle.h5"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/make_hdf5_oracle.py"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_hdf5_open_rw.py")

    add_executable(test_hdf5_write_oracle test/test_hdf5_write_oracle.f90)
    target_link_libraries(test_hdf5_write_oracle PRIVATE fortio)
    add_test(NAME hdf5_write_oracle COMMAND test_hdf5_write_oracle
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-written.h5")

    add_executable(test_hdf5_deflate test/test_hdf5_deflate.f90)
    target_link_libraries(test_hdf5_deflate PRIVATE fortio)
    add_test(NAME hdf5_deflate COMMAND test_hdf5_deflate
        "${CMAKE_CURRENT_BINARY_DIR}/hdf5-deflate.h5"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_hdf5_deflate.py")

    find_program(FORTIO_REFERENCE_NCGEN ncgen)
    if(FORTIO_REFERENCE_NCGEN)
        add_test(NAME ncgen_matches_netcdf_c
            COMMAND "${CMAKE_CURRENT_SOURCE_DIR}/test/test_ncgen.sh"
                $<TARGET_FILE:fortio_ncgen>
                "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/ncgen-example.cdl"
                "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/compare_netcdf.py"
                "${CMAKE_CURRENT_BINARY_DIR}/ncgen")
        set_tests_properties(ncgen_matches_netcdf_c PROPERTIES
            ENVIRONMENT "NCGEN=${FORTIO_REFERENCE_NCGEN}")
    endif()

    add_executable(test_netcdf_c_api capi/test_netcdf_c_api.c)
    target_link_libraries(test_netcdf_c_api PRIVATE fortio::netcdf_c)
    set_target_properties(test_netcdf_c_api PROPERTIES LINKER_LANGUAGE Fortran)
    if(CMAKE_Fortran_COMPILER_ID MATCHES "NVHPC|PGI")
        # nvfortran otherwise links the main program of a Fortran executable.
        target_link_options(test_netcdf_c_api PRIVATE -Mnomain)
    endif()
    add_test(NAME netcdf_c_api COMMAND test_netcdf_c_api
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-c-api.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_netcdf_c_api.py"
        "${CMAKE_CURRENT_BINARY_DIR}/netcdf-c-api-input.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/make_netcdf_c_api_input.py"
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-c-api-classic.nc")

    add_executable(test_netcdf4_groups test/test_netcdf4_groups.f90)
    target_link_libraries(test_netcdf4_groups PRIVATE fortio)
    add_test(NAME netcdf4_groups COMMAND test_netcdf4_groups
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-groups.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_netcdf4_groups.py"
        "${CMAKE_CURRENT_BINARY_DIR}/netcdf-c-groups.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/make_netcdf4_groups.py")

    add_executable(test_netcdf4_deflate test/test_netcdf4_deflate.f90)
    target_link_libraries(test_netcdf4_deflate PRIVATE fortio)
    add_test(NAME netcdf4_deflate COMMAND test_netcdf4_deflate
        "${CMAKE_CURRENT_BINARY_DIR}/netcdf4-deflate.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_netcdf4_deflate.py")

    add_executable(test_hdf5_tools_write test/test_hdf5_tools_write.f90)
    target_link_libraries(test_hdf5_tools_write PRIVATE fortio)
    add_test(NAME hdf5_tools_write COMMAND test_hdf5_tools_write
        "${CMAKE_CURRENT_BINARY_DIR}/hdf5-tools-written.h5")

    add_executable(test_hdf5_existing_open test/test_hdf5_existing_open.f90)
    target_link_libraries(test_hdf5_existing_open PRIVATE fortio)
    add_test(NAME hdf5_tools_existing_recreate_create
        COMMAND test_hdf5_existing_open
        "${CMAKE_CURRENT_BINARY_DIR}/hdf5-existing-recreate.h5" create)
    add_test(NAME hdf5_tools_existing_recreate
        COMMAND test_hdf5_existing_open
        "${CMAKE_CURRENT_BINARY_DIR}/hdf5-existing-recreate.h5" recreate)
    set_tests_properties(hdf5_tools_existing_recreate PROPERTIES
        DEPENDS hdf5_tools_existing_recreate_create)

    add_executable(test_hdf5_deferred_abort test/test_hdf5_deferred_abort.f90)
    target_link_libraries(test_hdf5_deferred_abort PRIVATE fortio)
    add_test(NAME hdf5_deferred_abort COMMAND python3
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_hdf5_deferred_abort.py"
        "$<TARGET_FILE:test_hdf5_deferred_abort>"
        "${CMAKE_CURRENT_BINARY_DIR}/hdf5-deferred-abort.h5")

    add_executable(test_hdf5_deferred_reopen test/test_hdf5_deferred_reopen.f90)
    target_link_libraries(test_hdf5_deferred_reopen PRIVATE fortio)
    add_test(NAME hdf5_deferred_reopen COMMAND python3
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_hdf5_deferred_reopen.py"
        "$<TARGET_FILE:test_hdf5_deferred_reopen>"
        "${CMAKE_CURRENT_BINARY_DIR}/hdf5-deferred-reopen")

    add_executable(test_thread_safety test/test_thread_safety.f90)
    target_link_libraries(test_thread_safety PRIVATE fortio OpenMP::OpenMP_Fortran)
    add_test(NAME thread_safety COMMAND test_thread_safety
        "${CMAKE_CURRENT_BINARY_DIR}/thread-oracle.h5"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/make_hdf5_oracle.py"
        "${CMAKE_CURRENT_BINARY_DIR}/thread-oracle.nc"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/oracle.cdl")

    add_executable(test_concurrent_hdf5_writes test/test_concurrent_hdf5_writes.f90)
    target_link_libraries(test_concurrent_hdf5_writes PRIVATE fortio OpenMP::OpenMP_Fortran)
    add_test(NAME concurrent_hdf5_writes COMMAND test_concurrent_hdf5_writes
        "${CMAKE_CURRENT_BINARY_DIR}/concurrent-writes.h5"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_thread_writes.py")

    add_executable(test_concurrent_netcdf4_writes
        test/test_concurrent_netcdf4_writes.f90)
    target_link_libraries(test_concurrent_netcdf4_writes
        PRIVATE fortio OpenMP::OpenMP_Fortran)
    add_test(NAME concurrent_netcdf4_writes COMMAND test_concurrent_netcdf4_writes
        "${CMAKE_CURRENT_BINARY_DIR}/concurrent-netcdf4"
        "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/verify_netcdf4_deflate.py")
endif()

if(FORTIO_INSTALL)
    install(FILES include/netcdf.h DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}")
    install(TARGETS fortio_ncgen RUNTIME DESTINATION "${CMAKE_INSTALL_BINDIR}")
    install(TARGETS fortio fortio_netcdf_c ${FORTIO_OWN_FORTZIP} EXPORT fortio-targets
        ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}"
        LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}"
        RUNTIME DESTINATION "${CMAKE_INSTALL_BINDIR}"
    )
    install(DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules/"
        DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}" FILES_MATCHING PATTERN "*.mod")
    install(EXPORT fortio-targets NAMESPACE fortio::
        DESTINATION "${CMAKE_INSTALL_LIBDIR}/cmake/fortio")

    configure_package_config_file(
        cmake/fortio-config.cmake.in
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-config.cmake"
        INSTALL_DESTINATION "${CMAKE_INSTALL_LIBDIR}/cmake/fortio"
    )
    write_basic_package_version_file(
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-config-version.cmake"
        VERSION "${PROJECT_VERSION}"
        COMPATIBILITY SameMajorVersion
    )
    install(FILES
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-config.cmake"
        "${CMAKE_CURRENT_BINARY_DIR}/fortio-config-version.cmake"
        DESTINATION "${CMAKE_INSTALL_LIBDIR}/cmake/fortio"
    )
endif()
