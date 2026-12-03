! SUBROUTINE prtxlc was moved from '../PRTAID.F90'
SUBROUTINE prtxlc(Umesfl, Sclu, Sgrp, Lincnt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal.
   !  It also returns LINCNT, the number of lines printed.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(INOUT) :: Lincnt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  LINCNT - count of lines printed

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: maxlin, scnini

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxcnt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   maxlin = 20
   scnini = 0

   CALL pmxcnt(Umesfl, Sclu, Sgrp, maxlin, scnini, Lincnt)

END SUBROUTINE prtxlc


! SUBROUTINE prntxr was moved from '../PRTAID.F90'
SUBROUTINE prntxr(Umesfl, Sclu, Sgrp, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal with
   !  an decimal value appended to the end of the first line.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   REAL, INTENT(IN) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  RVAL   - array containing decimals to include

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: iwrt, maxlin, rnum, scnini
   REAL, DIMENSION(1) :: rrval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   maxlin = 20
   scnini = 0
   rnum = 1
   rrval(1) = Rval
   iwrt = 0

   CALL pmxtxr(Umesfl, Sclu, Sgrp, maxlin, scnini, iwrt, rnum, rrval)

END SUBROUTINE prntxr


! SUBROUTINE prntxd was moved from '../PRTAID.F90'
SUBROUTINE prntxd(Umesfl, Sclu, Sgrp, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal with
   !  a double precision value appended to the end of the first line.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   REAL(KIND=REAL64), INTENT(IN) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  DVAL   - array containing decimals to include

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64), DIMENSION(1) :: ddval
   INTEGER :: dnum, iwrt, maxlin, scnini

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   maxlin = 20
   scnini = 0
   dnum = 1
   ddval(1) = Dval
   iwrt = 0

   CALL pmxtxd(Umesfl, Sclu, Sgrp, maxlin, scnini, iwrt, dnum, ddval)

END SUBROUTINE prntxd


! SUBROUTINE prntxa was moved from '../PRTAID.F90'
SUBROUTINE prntxa(Umesfl, Sclu, Sgrp, Clen, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal
   !  with an ascii value (CVAL) of length LEN appended to the
   !  end of the first line.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Clen
   CHARACTER(1), DIMENSION(Clen), INTENT(IN) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  CLEN   - length of character string
   !  CVAL   - ascii value to append at end of first line

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cnum, iwrt, maxlin, scnini
   INTEGER, DIMENSION(1) :: iclen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxa

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   maxlin = 20
   scnini = 0
   cnum = 1
   iwrt = 0
   iclen(1) = Clen

   CALL pmxtxa(Umesfl, Sclu, Sgrp, maxlin, scnini, iwrt, cnum, iclen, Cval)

END SUBROUTINE prntxa


! SUBROUTINE pmxupd was moved from '../PRTAID.F90'
SUBROUTINE pmxupd(Messfl, Sclu, Sgrp, Init, Ilen, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  display update of a screen generated by PMXTXI

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Init
   INTEGER, DIMENSION(2), INTENT(IN) :: Ilen
   INTEGER, DIMENSION(2), INTENT(IN) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  SCLU   - cluster number on message file
   !  SGRP   - group number on message file
   !  INIT   - flag indicating first write to screen
   !  ILEN   - length of integer values
   !  IVAL   - integer values to be displayed

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: ip1, ip2

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(1) :: chand
   INTEGER :: i, i1, i80, ioff, j, just, len, lin
   CHARACTER(1), DIMENSION(10) :: lbuf1
   CHARACTER(10) :: lbuff
   CHARACTER(1), DIMENSION(80) :: tbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(lbuff, lbuf1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, strfnd, zcmdon, zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrins, gettxt, intchr, zbldwr, zipc, zwrscr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i80 = 80
   just = 0
   blnk = " "
   chand(1) = "&"

   IF (Init == 1) THEN
      !     different question than last time, get new text
      CALL zipc(i80, blnk, tbuff)
      len = 80
      CALL gettxt(Messfl, Sclu, Sgrp, len, tbuff)
      ip1 = strfnd(len, tbuff, i1, chand)
      CALL intchr(Ival(1), Ilen(1), just, i, lbuf1)
      tbuff(ip1) = lbuf1(1)
      len = len + Ilen(1)
      DO i = 2, Ilen(1)
         CALL chrins(len, ip1 + i - 1, lbuf1(i), tbuff)
      END DO
      ip2 = strfnd(len, tbuff, i1, chand)
      CALL intchr(Ival(2), Ilen(2), just, i, lbuf1)
      tbuff(ip2) = lbuf1(1)
      len = len + Ilen(2)
      DO i = 2, Ilen(2)
         CALL chrins(len, ip2 + i - 1, lbuf1(i), tbuff)
      END DO
      i = 78
      len = lenstr(i, tbuff)
      CALL zbldwr(len, tbuff, i1, i1, j)
      IF (len < 78) THEN
         !        offset integer positions for centering
         ioff = INT((78 - len) / 2 + 1.51, KIND=KIND(ioff))
         ip1 = ip1 + ioff
         ip2 = ip2 + ioff
      END IF
   ELSE
      !     same message as last time, just update numbers
      lbuff = " "
      i = 20
      IF (zcmdon(i) == 1) THEN
         !        'Quiet' available, smaller data window
         lin = 6
      ELSE
         !        'Quiet' not available, larger data window
         lin = 9
      END IF
      CALL intchr(Ival(1), Ilen(1), just, i, lbuf1)
      len = zlntxt(lbuff)
      CALL zwrscr(lbuff(1:len), lin, ip1)
      lbuff = " "
      CALL intchr(Ival(2), Ilen(2), just, i, lbuf1)
      len = zlntxt(lbuff)
      CALL zwrscr(lbuff(1:len), lin, ip2)
   END IF

END SUBROUTINE pmxupd
