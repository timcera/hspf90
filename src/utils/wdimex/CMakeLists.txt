add_executable(wdimex WDIMEX.F90 WDIMEZ.F90)
target_link_libraries(wdimex PRIVATE hspf90_lib)

install(TARGETS wdimex RUNTIME DESTINATION ${INSTALL_BINDIR})
