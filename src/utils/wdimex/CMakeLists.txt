

add_executable(wdimex WDIMEX.FOR WDIMEZ.FOR)
target_link_libraries(wdimex PRIVATE hspf_lib)

install (PROGRAMS ${CMAKE_CURRENT_BINARY_DIR}/wdimex DESTINATION bin)
