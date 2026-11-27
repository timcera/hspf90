!

SUBROUTINE ucirea(Messfl, Ucifl, Pthnam, Wdmsfl, Dpraqf, Emfg, Files, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Ucifl
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(OUT) :: Dpraqf
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN), DIMENSION(15) :: Files
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(20) :: chstr
   CHARACTER(1), DIMENSION(20) :: chstr1
   REAL :: depsum
   INTEGER :: ecount, i0, i1, lpth, sclu, sgrp
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL filset, getdep, hdmest, interp, prntxt, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Read a UCI file from disk and perform preliminary checks.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     UCIFL  - Fortran unit number for UCI file
   !     RETCOD - return code, -1 - not a HSPF UCI file, -2 problem with parms
   !     DPRAQF - Subjective value for deep aquifer recharge (hspexp)
   !     PTHNAM - character string of path of options selected to get here
   !     EMFG   - english/metric units flag (1-eng,2-metric)
   !     WDMSFL - wdm file unit number
   !     FILES  - array of hspf file unit numbers

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr1, chstr)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))
   IF (lpth > 0) THEN
      !       path name available
      wndnam = "Get (" // Pthnam(1)(1:lpth) // "G)"
   ELSE
      !       no pathname
      wndnam = "Get (G)"
   END IF
   CALL zwnset(wndnam)

   !     reading uci file message
   sclu = 201
   sgrp = 51
   CALL hdmest(i0, Messfl, sclu, sgrp)

   !     set up uci in memory and associated files
   CALL filset(Messfl, Ucifl, Wdmsfl, Files, ecount, Retcod)

   IF (ecount == 0 .AND. Retcod == 0) THEN
      !       a clean run data set was found
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "Get (" // Pthnam(1)(1:lpth) // "G)"
      ELSE
         !         no pathname
         wndnam = "Get (G)"
      END IF
      CALL zwnset(wndnam)
      !       preprocessing uci file message
      sclu = 201
      sgrp = 58
      CALL hdmest(i0, Messfl, sclu, sgrp)

      !       interpret it but dont make instruction files
      CALL interp(sclu, i0, Files, Emfg, Retcod)

      IF (Retcod == 0) THEN
         !         check DEEPFR values in perlnd for hspexp subjective paramater
         CALL getdep(depsum)
         !           there is deep aquifer recharge
         IF (depsum > 0.0) Dpraqf = 1
      END IF
   END IF

   IF (Retcod/=0 .OR. ecount/=0) THEN
      !       let user know there was a problem
      sclu = 55
      sgrp = 16
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "Get (" // Pthnam(1)(1:lpth) // "G) Problem"
      ELSE
         !         no pathname
         wndnam = "Get (G) Problem"
      END IF
      CALL zwnset(wndnam)
      CALL prntxt(Messfl, sclu, sgrp)
   END IF

END SUBROUTINE ucirea


SUBROUTINE aqvrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !     + + + PURPOSE + + +
   !     Dummy routine to include unix what version information for the
   !     newaqt library.

   !     + + + LOCAL VARIABLES + + +
   CHARACTER(LEN=64) :: versn

   !     + + + END SPECIFICATIONS + + +

   INCLUDE 'FVERSN.INC'

END SUBROUTINE aqvrsn
