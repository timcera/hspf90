! SUBROUTINE q2init was moved from '../Z1UTIL.F90'
SUBROUTINE q2init(Messfl, Sclu, Sgrp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set values in common for a 2-dimensional data screen
   !  from information off the message file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  SCLU   - cluster number on message file
   !  SGRP   - group number on message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, retcod

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wmsgtp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wmsgtp(Messfl, Sclu, Sgrp, i, retcod)

   IF (retcod/=0) THEN
      !     problem reading parms, echo to ERROR.FIL
      WRITE(99, *) "Problem reading information from message file."
      WRITE(99, *) "MESSFL,SCLU,SGRP,RETCOD", Messfl, Sclu, Sgrp, retcod
   END IF

END SUBROUTINE q2init


! SUBROUTINE q2edit was moved from '../Z1UTIL.F90'
SUBROUTINE q2edit(Nrow, Iret)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Edit screen of 2-dimensional data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(INOUT) :: Iret

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NROW   - number of rows of data values
   !  IRET   - value of user exit command

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zedit1

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  perform data screen editing
   CALL zedit1(Nrow, Iret)

END SUBROUTINE q2edit
