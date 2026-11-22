set(SRCS
    ADUTIL.F90
    MSEXPT.F90
    MSIMPT.F90
    PRTFIL.F90
    USYS.F90 # Generic Fortran2003
    UTWDMD.F90
    UTWDMF.F90
    UTWDT1.F90
    WDATM1.F90
    WDMCHK.F90
    WDMESS.F90
    WDOP.F90
    ZTWDMF.F90)

# The following is a test to make sure that the RECL was correctly set within
# WDOP.FOR.  It is only appropriate for the Intel compiler.

# set_source_files_properties(WDOP.FOR PROPERTIES COMPILE_FLAGS "-assume
# byterecl" )

abspath("${SRCS}" NSRCS)

set(ADWDM_SRCS
    "${NSRCS}"
    PARENT_SCOPE)
