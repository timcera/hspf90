
add_executable(mkcom MKCOM.FOR)
target_link_libraries(mkcom hspf_lib)
install(TARGETS mkcom DESTINATION bin)
