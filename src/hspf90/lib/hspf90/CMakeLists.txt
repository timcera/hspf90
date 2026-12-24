project(
  libhspf90
  VERSION ${HSPF90_VERSION}
  DESCRIPTION "HSPF90 Library"
  LANGUAGES Fortran)

enable_language(Fortran)

# Include HEC sources into this combined library
add_subdirectory(../hec hec_sources)

add_subdirectory(ADWDM)
add_subdirectory(AIDE)
add_subdirectory(ANN)
add_subdirectory(HSPF90)
add_subdirectory(NEWAQT)
add_subdirectory(UTIL)
add_subdirectory(WAIDE)
add_subdirectory(WDM)

set(SCRATCH_STATE_SRCS
    ${CMAKE_SOURCE_DIR}/src/hspf90/lib/hspf90/HSPF90/SCRATCHBASE.F90
    ${CMAKE_SOURCE_DIR}/src/hspf90/lib/hspf90/HSPF90/SCRATCHSTATE.F90
    ${CMAKE_SOURCE_DIR}/src/include/TSSSCRATCHSTATE.F90
    ${HSPF_SCRATCH_STATE_INCLUDES})

set_source_files_properties(
    ${HSPF_SCRATCH_STATE_INCLUDES}
    PROPERTIES HEADER_FILE_ONLY TRUE)
set_source_files_properties(
    ${CMAKE_SOURCE_DIR}/src/hspf90/lib/hspf90/HSPF90/SCRATCHSTATE.F90
    PROPERTIES OBJECT_DEPENDS "${HSPF_SCRATCH_STATE_INCLUDES}")

if(WIN32)
  set(_executable_path_platform HSPF_PLATFORM_WINDOWS)
elseif(APPLE)
  set(_executable_path_platform HSPF_PLATFORM_MACOS)
elseif(CMAKE_SYSTEM_NAME STREQUAL "Linux")
  set(_executable_path_platform HSPF_PLATFORM_LINUX)
endif()
if(_executable_path_platform)
  set_source_files_properties(
    "${CMAKE_CURRENT_SOURCE_DIR}/HSPF90/FHSMES.F90"
    PROPERTIES COMPILE_DEFINITIONS "${_executable_path_platform}")
endif()

# COMBINED LIBRARY with all sources from both libhec and libhspf90
add_library(
  hspf90_lib SHARED
  ${HEC_SRCS}
  ${HSPDSS_SRCS}
  ${HSPF_SRCS}
  ${WDM_SRCS}
  ${UTIL_SRCS}
  ${ADWDM_SRCS}
  ${AIDE_SRCS}
  ${ANN_SRCS}
  ${NEWAQT_SRCS}
  ${WAIDE_SRCS}
  ${SCRATCH_STATE_SRCS})

target_link_libraries(hspf90_lib hspf_shared_state)
target_include_directories(
  hspf90_lib
  PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/HSPF90/HSPF_SCRATCH_STATE")

# Cross-platform install: LIBRARY type handles DLL on Windows, .so on Unix
install(
  TARGETS hspf90_lib RUNTIME_DEPENDENCY_SET hspf_runtime
  LIBRARY DESTINATION ${INSTALL_LIBDIR}
  RUNTIME DESTINATION ${INSTALL_BINDIR})
