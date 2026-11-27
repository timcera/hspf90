SUBROUTINE hec_abort
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   REAL :: x, y
   !
   ! End of declarations
   !

   !     TEMPOARY ABORT ROUTINE FOR NON-HARRIS SITES

   WRITE(6, 99001)
   99001 FORMAT(//, " ***** PROGRAM CALLED ABORT *****", //)

   !     GET THE SQUARE ROOT OF A NEGATIVE NUMBER TO CAUSE A FATAL ERROR
   x = sin(0.2)
   x = -x
   y = sqrt(x)
   WRITE(6, *) y
   STOP
END SUBROUTINE hec_abort
