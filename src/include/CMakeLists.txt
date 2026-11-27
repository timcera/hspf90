add_library(hspf_shared_state OBJECT
    CFBUFFSTATE.F90
    CDRLOCSTATE.F90
    CALLBACKSTATE.F90
    COLORSTATE.F90
    CPTHNMSTATE.F90
    NUMCONSTSTATE.F90
    HIDDENFIELDSTATE.F90
    OPTIONFIELDSTATE.F90
    RESPONSESTATE.F90
    GLOBALRESPONSESTATE.F90
    ZCNTRLSTATE.F90
    CIFLTBSTATE.F90
    SCREENFIELDSTATE.F90
)

set(module_dir "${CMAKE_CURRENT_BINARY_DIR}/modules")
set_target_properties(
    hspf_shared_state
    PROPERTIES Fortran_MODULE_DIRECTORY "${module_dir}"
)
target_include_directories(hspf_shared_state PUBLIC "${module_dir}")
