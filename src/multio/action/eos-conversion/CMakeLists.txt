# Optional OpenMP for the point loops (pragmas are ignored without it)
find_package(OpenMP COMPONENTS CXX QUIET)
set(_eos_omp_libs "")
if(OpenMP_CXX_FOUND)
    set(_eos_omp_libs OpenMP::OpenMP_CXX)
endif()

ecbuild_add_library(

    TARGET multio-action-eos-conversion

    TYPE SHARED # Due to reliance on factory self registration this library cannot be static

    SOURCES
        EosConversion.cc
        EosConversion.h

    PRIVATE_INCLUDES
        ${ECKIT_INCLUDE_DIRS}

    CONDITION HAVE_GSW

    PUBLIC_LIBS
        multio
        atlas

    PRIVATE_LIBS
        gswteos-10
        ${_eos_omp_libs}
)
