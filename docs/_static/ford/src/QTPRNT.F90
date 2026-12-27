!

SUBROUTINE error(Messfl, Sclu, Sgrp, Fiou)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine writes an error message to the output file FIOU,
   !     then stops the program.  Only used for fatal system errors.
   !     Error messages are from the message file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Fiou

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file containing error message
   !     SCLU   - group containing error message
   !     SGRP   - question number containing error message
   !     FIOU   - output file unit number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL prntxt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   WRITE(Fiou, 99001)
   CALL prntxt(Messfl, Sclu, Sgrp)
   !     maybe print 'run terminated'?
   WRITE(Fiou, 99001)
   !     close files

   STOP

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(76("*"))
END SUBROUTINE error


SUBROUTINE prterr(Messfl, Wndnam, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine prints an error from the message file to the terminal.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(*), INTENT(IN) :: Wndnam
   INTEGER, INTENT(IN) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file containing text to print
   !     WNDNAM - window name for message
   !     RETCOD - error return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL prntxt, zwnset

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set window name
   CALL zwnset(Wndnam)
   !     display message based on return code
   sclu = 50
   sgrp = abs(Retcod)
   CALL prntxt(Messfl, sclu, sgrp)

END SUBROUTINE prterr
