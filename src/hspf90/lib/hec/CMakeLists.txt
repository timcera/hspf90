# This project is now merged into libhspf90 - just collect sources for parent
# scope
project(libhec Fortran)

set(CMAKE_Fortran_FLAGS ${libanne_Fortran_FLAGS})

add_subdirectory(HSPDSS)
add_subdirectory(HEC)

# Export sources to parent scope (libhspf90) for combined library
set(HEC_SRCS
    ${HEC_SRCS}
    PARENT_SCOPE)
set(HSPDSS_SRCS
    ${HSPDSS_SRCS}
    PARENT_SCOPE)
