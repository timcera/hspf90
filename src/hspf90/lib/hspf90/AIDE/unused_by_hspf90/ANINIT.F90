! SUBROUTINE aninit was moved from '../ANINIT.F90'
SUBROUTINE aninit(Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Initialize environment for ANNIE application and open the
   !  WDM message file.   Uses MESSAGE.WDM for the name of the
   !  message file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(64) :: wdname, versn

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL aninix

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  version info for what on unix
   INCLUDE 'FVERSN.INC'

   INCLUDE 'FMSGWD.INC'
   CALL aninix(Wdmsfl, wdname)

END SUBROUTINE aninit


! SUBROUTINE anclos was moved from '../ANINIT.F90'
SUBROUTINE anclos(Messfl)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  close message file and scratch pad file,
   !  write out scratch pad file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Messfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file

   !  + + + COMMON BLOCKS + + +
   !  INCLUDE 'CTERIF.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !  INTEGER     J,NLOGFL,ERRFLG,DONFG,TLOGFL,FSCLU,SGRP,RESP
   !  CHARACTER*1 TBUFF(80)

   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: ctyp, i, i1, prmind

   !  + + + FUNCTIONS + + +
   !  INTEGER     LENSTR

   INTEGER, EXTERNAL :: zcmdon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, colset, qfclos, scclal, scprbf, zemstp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  save log file unit number
   !  TLOGFL= LOGFL
   !  turn off log file
   !  LOGFL= 0

   !  does user want to save log file(1-N,2-Y)
   !  FSCLU= 2
   !  SGRP = 61
   !  CALL QRESP (MESSFL,FSCLU,SGRP,RESP)
   !  IF (RESP.EQ.2) THEN
   !  yes, save log file as new file name
   !  SGRP= 62
   !  CALL QFOPEN (MESSFL,FSCLU,SGRP,NLOGFL,ERRFLG)
   !  IF (ERRFLG.EQ.0) THEN
   !  new file opened ok, end of file log file and rewind it
   !  ENDFILE(TLOGFL)
   !  REWIND(TLOGFL)
   !  DONFG= 0
   !  J= 80
   !10       CONTINUE
   !  read from TLOGFL and write to NLOGFL
   !  READ (TLOGFL,1000,END=20) TBUFF
   !  WRITE (NLOGFL,1000) (TBUFF(I),I=1,LENSTR(J,TBUFF))
   !  GO TO 30

   !20         CONTINUE
   !  get here on end of file
   !  CALL QFCLOS(NLOGFL,DONFG)
   !  DONFG= 1

   !30         CONTINUE
   !  IF (DONFG.EQ.0) GO TO 10
   !  END IF
   !  END IF

   !  reset to standard colors (grey on black)
   CALL colset(7, 0)
   !  clear the screen
   CALL scclal
   i1 = 1
   blnk(1) = " "
   i = 0
   CALL scprbf(i1, i, i1, blnk)
   !  close down message file and log file
   i = 0
   CALL qfclos(Messfl, i)
   !  CALL QFCLOS(TLOGFL,I)
   i = 21
   !       write and close scratch pad file (if it is being used)
   IF (zcmdon(i) == 1) CALL zemstp

   prmind = 1
   CALL anprgt(prmind, ctyp)
   IF (ctyp > 3) THEN
      !     enable mouse
      WRITE(*, 99001) char(27)
      !     EXTERNAL    LENSTR, QRESP, QFOPEN

      !     + + + FORMATS + + +
      !1000 FORMAT (80A1)
      99001 FORMAT(1X, a1, "[?9r")
      WRITE(*, *) "MOUSE DISABLED"
   END IF

END SUBROUTINE anclos
