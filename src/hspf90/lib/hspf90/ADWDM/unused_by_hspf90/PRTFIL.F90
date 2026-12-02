! SUBROUTINE pmxtfr was moved from '../PRTFIL.F90'
SUBROUTINE pmxtfr(umesfl, funit, sclu, sgrp, rnum, rval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: real64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to an output file.
   !  It fills in values from RVAL whenever a delimeter is found.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: umesfl
   INTEGER, INTENT(IN) :: funit
   INTEGER, INTENT(IN) :: sclu
   INTEGER, INTENT(IN) :: sgrp
   INTEGER, INTENT(IN) :: rnum
   REAL, INTENT(IN), DIMENSION(rnum) :: rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of message file containing text
   !  FUNIT  - Fortran unit number of output file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  RNUM   - number of reals to include in message
   !  RVAL   - array containing reals to be included in text

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(1), SAVE :: clen, ival
   CHARACTER(1), DIMENSION(1), SAVE :: cval
   REAL(kind=real64), DIMENSION(1), SAVE :: dval
   INTEGER, DIMENSION(50), SAVE :: otyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: onum

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA otyp, ival, dval, cval, clen/50*2, 999, -999.0, " ", 1/

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxf

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   onum = rnum
   CALL pmxtxf(umesfl, funit, sclu, sgrp, onum, otyp, ival, rval, dval, clen, cval)

END SUBROUTINE pmxtfr
