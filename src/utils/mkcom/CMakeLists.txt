add_executable(mkcom MKCOM.F90)
target_link_libraries(mkcom hspf_lib)
install(TARGETS mkcom DESTINATION bin)
