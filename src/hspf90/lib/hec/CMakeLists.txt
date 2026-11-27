project(libhec Fortran)

set(CMAKE_Fortran_FLAGS ${libanne_Fortran_FLAGS})

add_subdirectory(HSPDSS)
add_subdirectory(HEC)

set(SCRATCH_STATE_SRCS
    ${CMAKE_SOURCE_DIR}/src/hspf90/lib/hspf90/HSPF90/SCRATCHSTATE.F90
    ${CMAKE_SOURCE_DIR}/src/include/TSSSCRATCHSTATE.F90)

if(UNIX)
  add_library(hec SHARED ${HEC_SRCS} ${HSPDSS_SRCS} ${SCRATCH_STATE_SRCS})
else()
  add_library(hec STATIC ${HEC_SRCS} ${HSPDSS_SRCS} ${SCRATCH_STATE_SRCS})
endif()

target_link_libraries(hec hspf_shared_state)

install(TARGETS hec DESTINATION lib)
