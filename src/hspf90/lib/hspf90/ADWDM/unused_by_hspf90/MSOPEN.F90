!

SUBROUTINE wmsgop(Wdmsfl, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: ronwfg
   CHARACTER(64) :: wdname
   EXTERNAL wdbopn
   !
   ! End of declarations
   !
   INCLUDE 'FMSGWD.INC'

   !  + + + PURPOSE + + +
   !  Opens the message file containing the standard set of clusters.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of the WDM file
   !  RETCOD - return code
   !  0 - successful open
   !  1 - successful open, but invalid WDM file
   !  <0 - error on open, -IOSTAT, compiler specific

   !  + + + LOCAL VARIABLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   !  open generic message file containing standard clusters
   ronwfg = 1
   CALL wdbopn(Wdmsfl, wdname, ronwfg, Retcod)

END SUBROUTINE wmsgop
