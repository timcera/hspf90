project(libhec Fortran)

set(CMAKE_Fortran_FLAGS ${libanne_Fortran_FLAGS})

add_subdirectory(HSPDSS)
add_subdirectory(HEC)

if(UNIX)
  add_library(hec SHARED ${HEC_SRCS} ${HSPDSS_SRCS})
else()
  add_library(hec STATIC ${HEC_SRCS} ${HSPDSS_SRCS})
endif()

install(TARGETS hec DESTINATION lib)
