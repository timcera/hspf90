project(
    libhspf90
    VERSION ${HSPF90_VERSION}
    DESCRIPTION "HSPF90 Library"
    LANGUAGES Fortran C
)

enable_language(Fortran)
enable_language(C)

add_subdirectory(ADWDM)
add_subdirectory(AIDE)
add_subdirectory(ANN)
add_subdirectory(HSPF90)
add_subdirectory(NEWAQT)
add_subdirectory(SWMM5_DYNAMIC_WAVE)
add_subdirectory(UTIL)
add_subdirectory(WAIDE)
add_subdirectory(WDM)

if(UNIX)
  add_library(
    hspf90_lib SHARED
    ${HSPF_SRCS}
    ${WDM_SRCS}
    ${UTIL_SRCS}
    ${ADWDM_SRCS}
    ${AIDE_SRCS}
    ${ANN_SRCS}
    ${NEWAQT_SRCS}
    ${SWMM5_DYNAMIC_WAVE_SRCS}
    ${WAIDE_SRCS})
else()
  add_library(
    hspf90_lib STATIC
    ${HSPF_SRCS}
    ${WDM_SRCS}
    ${UTIL_SRCS}
    ${ADWDM_SRCS}
    ${AIDE_SRCS}
    ${ANN_SRCS}
    ${NEWAQT_SRCS}
    ${SWMM5_DYNAMIC_WAVE_SRCS}
    ${WAIDE_SRCS})
endif()

target_link_libraries(hspf90_lib hec)
target_link_libraries(hspf90_lib hspf_shared_state)

install(TARGETS hspf90_lib DESTINATION lib)
