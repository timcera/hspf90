add_executable(wdmrx PATCH1.F90 WDMRX.F90)
target_link_libraries(wdmrx hspf90_lib)
install(TARGETS wdmrx RUNTIME_DEPENDENCY_SET hspf_runtime
        RUNTIME DESTINATION ${INSTALL_BINDIR})
