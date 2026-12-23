add_executable(hspf90 HSPFBAT.F90 HSPSTA.F90)

target_link_libraries(hspf90 hspf90_lib)

# Windows stack size fix: Default Windows stack (64KB) is too small for HSPF
# Increase to 8MB like Linux default to prevent segmentation faults Using
# gfortran-compatible linker flags with MinGW's --stack option
if(WIN32)
  # MinGW linker: use --stack N to set initial stack size
  target_link_options(hspf90 PRIVATE "LINKER:--stack=8388608")
endif()

install(TARGETS hspf90 RUNTIME_DEPENDENCY_SET hspf_runtime
        RUNTIME DESTINATION ${INSTALL_BINDIR})
