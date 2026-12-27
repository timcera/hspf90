SUBROUTINE chkwdm(Wdmsfl, Messu, Msgfl, Ecount)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Initialize arrays needed for wdmsfl routines

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - watershed data management file unit number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file
   !     ECOUNT - count(s) of specific errors

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: retcod, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti, wdflck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 206
   !     initialize array for wdms routines
   CALL wdflck(Wdmsfl, retcod)

   IF (retcod/=0) THEN
      !       wdms routines not successfully initialized, must terminate
      !       run at this point
      CALL omsti(retcod)
      sgrp = 1
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

END SUBROUTINE chkwdm
