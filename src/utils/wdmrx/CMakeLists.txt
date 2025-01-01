
add_executable(wdmrx PATCH1.FOR WDMRX.FOR)
target_link_libraries(wdmrx hspf_lib)
install(TARGETS wdmrx DESTINATION bin)
