add_executable(wdmrx PATCH1.F90 WDMRX.F90)
target_link_libraries(wdmrx hspf90_lib)
install(TARGETS wdmrx RUNTIME DESTINATION ${INSTALL_BINDIR})
