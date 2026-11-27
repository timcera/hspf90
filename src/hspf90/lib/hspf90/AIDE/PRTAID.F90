!

SUBROUTINE prntxt(Umesfl, Sclu, Sgrp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: maxlin, scnini

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   maxlin = 20
   scnini = 0

   CALL pmxtxt(Umesfl, Sclu, Sgrp, maxlin, scnini)

END SUBROUTINE prntxt


SUBROUTINE pmxtxt(Umesfl, Sclu, Sgrp, Maxlin, Scnini)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal.
   !  It prompts the user every MAXLIN lines to be sure its ok
   !  to continue.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Maxlin
   INTEGER, INTENT(IN) :: Scnini

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  MAXLIN - maximum number of lines to print before more prompt
   !  SCNINI - screen initialization flag (-1 - dont clear anything,
   !  0 - clear in EMIFE mode only
   !  1 - always clear)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: lincnt

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxcnt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL pmxcnt(Umesfl, Sclu, Sgrp, Maxlin, Scnini, lincnt)

END SUBROUTINE pmxtxt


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


SUBROUTINE pmxcnt(Umesfl, Sclu, Sgrp, Maxlin, Scnini, Lincnt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal.
   !  It prompts the user every MAXLIN lines to be sure its ok
   !  to continue.  It also returns the number of lines printed.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Maxlin
   INTEGER, INTENT(IN) :: Scnini
   INTEGER, INTENT(INOUT) :: Lincnt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  MAXLIN - maximum number of lines to print before more prompt
   !  SCNINI - screen initialization flag (-1 - dont clear anything,
   !  0 - clear in EMIFE mode only
   !  1 - always clear)
   !  LINCNT - count of lines printed

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: iwrt

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxcnw

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   iwrt = 0

   CALL pmxcnw(Umesfl, Sclu, Sgrp, Maxlin, Scnini, iwrt, Lincnt)

END SUBROUTINE pmxcnt


SUBROUTINE pmxcnw(Umesfl, Sclu, Sgrp, Maxlin, Scnini, Iwrt, Lincnt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal.
   !  It prompts the user every MAXLIN lines to be sure its ok
   !  to continue.  It also returns the number of lines printed.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Maxlin
   INTEGER, INTENT(IN) :: Scnini
   INTEGER, INTENT(IN) :: Iwrt
   INTEGER, INTENT(INOUT) :: Lincnt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  MAXLIN - maximum number of lines to print before more prompt
   !  SCNINI - screen initialization flag (-1 - dont clear anything,
   !  0 - clear in EMIFE mode only
   !  1 - always clear)
   !  IWRT   - 1 - write and go, 0 - write and wait for user acknowledge
   !  -1 - dont write yet (EMIFE only)
   !  LINCNT - count of lines printed

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cont, donfg, initfg, linit, lwrt, olen
   CHARACTER(1), DIMENSION(78) :: txt

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wmsgtt, zbldwr, ztxini

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Lincnt = 0
   donfg = 0

   IF (Scnini >= 0) THEN
      !     initialize the menu for EMIFE screen
      linit = 1
      CALL ztxini
   ELSE
      !     dont initialize menu for EMIFE
      linit = 0
   END IF

   initfg = 1
   Loop_1_1: DO
      !     get next record of text
      olen = 78
      CALL wmsgtt(Umesfl, Sclu, Sgrp, initfg, olen, txt, cont)
      initfg = 0

      Lincnt = Lincnt + 1
      !     build output screen (EMIFE style)
      IF (cont == 1) THEN
         !        building screen
         lwrt = -1
      ELSE
         !        screen complete
         lwrt = Iwrt
      END IF
      CALL zbldwr(olen, txt, linit, lwrt, donfg)
      IF (donfg/=0) THEN
         !        completed screen, initialize next time through
         linit = 1
      ELSE
         !        dont initialize next time through
         linit = 0
      END IF

      IF (donfg > 1 .OR. cont/=1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE pmxcnw


SUBROUTINE prntxi(Umesfl, Sclu, Sgrp, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal with
   !  an integer value appended to the end of the first line.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  IVAL   - integer value to append at end of first line

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(1) :: iival
   INTEGER :: inum, iwrt, maxlin, scnini

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   maxlin = 20
   scnini = 0
   inum = 1
   iival(1) = Ival
   iwrt = 0

   CALL pmxtxi(Umesfl, Sclu, Sgrp, maxlin, scnini, iwrt, inum, iival)

END SUBROUTINE prntxi


SUBROUTINE pmxtxi(Umesfl, Sclu, Sgrp, Maxlin, Scnini, Iwrt, Inum, Ival)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal.
   !  It fills in values from IVAL whenever delimeter is found.
   !  It prompts the user every MAXLIN lines to be sure its ok
   !  to continue.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Maxlin
   INTEGER, INTENT(IN) :: Scnini
   INTEGER, INTENT(IN) :: Iwrt
   INTEGER, INTENT(IN) :: Inum
   INTEGER, DIMENSION(Inum), INTENT(IN) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  MAXLIN - maximum number of lines to print before more prompt
   !  SCNINI - screen initialization flag (-1 - dont clear anything,
   !  0 - clear in EMIFE mode only
   !  1 - always clear)
   !  IWRT   - 1 - write and go, 0 - write and wait for user acknowledge
   !  -1 - dont write yet (EMIFE only)
   !  INUM   - number of integers to include in message
   !  IVAL   - array containing integers to include

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(1) :: clen
   CHARACTER(1), DIMENSION(1) :: cval
   REAL(KIND=REAL64), DIMENSION(1) :: dval
   INTEGER :: i, onum
   INTEGER, DIMENSION(50) :: otyp
   REAL, DIMENSION(1) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxm

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rval(1) = -999.0
   dval(1) = -999.0
   clen(1) = 1
   cval(1) = " "
   onum = Inum
   DO i = 1, onum
      otyp(i) = 1
   END DO

   CALL pmxtxm(Umesfl, Sclu, Sgrp, Maxlin, Scnini, onum, otyp, Iwrt, Ival, rval, dval, clen, cval)

END SUBROUTINE pmxtxi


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


SUBROUTINE pmxtxr(Umesfl, Sclu, Sgrp, Maxlin, Scnini, Iwrt, Rnum, Rval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal.
   !  It fills in values from RVAL whenever delimeter is found.
   !  It prompts the user every MAXLIN lines to be sure its ok
   !  to continue.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Maxlin
   INTEGER, INTENT(IN) :: Scnini
   INTEGER, INTENT(IN) :: Iwrt
   INTEGER, INTENT(IN) :: Rnum
   REAL, DIMENSION(Rnum), INTENT(IN) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  MAXLIN - maximum number of lines to print before more prompt
   !  SCNINI - screen initialization flag (-1 - dont clear anything,
   !  0 - clear in EMIFE mode only
   !  1 - always clear)
   !  IWRT   - 1 - write and go, 0 - write and wait for user acknowledge
   !  -1 - dont write yet (EMIFE only)
   !  RNUM   - number of decimal numbers to include in message
   !  RVAL   - array containing numbers to include

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(1) :: clen, ival
   CHARACTER(1), DIMENSION(1) :: cval
   REAL(KIND=REAL64), DIMENSION(1) :: dval
   INTEGER :: i, onum
   INTEGER, DIMENSION(50) :: otyp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxm

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ival(1) = -999
   dval(1) = -999.0
   clen(1) = 1
   cval(1) = " "
   onum = Rnum
   DO i = 1, onum
      otyp(i) = 2
   END DO

   CALL pmxtxm(Umesfl, Sclu, Sgrp, Maxlin, Scnini, onum, otyp, Iwrt, ival, Rval, dval, clen, cval)

END SUBROUTINE pmxtxr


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


SUBROUTINE pmxtxd(Umesfl, Sclu, Sgrp, Maxlin, Scnini, Iwrt, Dnum, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal.
   !  It fills in values from DVAL whenever delimeter is found.
   !  It prompts the user every MAXLIN lines to be sure its ok
   !  to continue.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Maxlin
   INTEGER, INTENT(IN) :: Scnini
   INTEGER, INTENT(IN) :: Iwrt
   INTEGER, INTENT(IN) :: Dnum
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(IN) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  MAXLIN - maximum number of lines to print before more prompt
   !  SCNINI - screen initialization flag (-1 - dont clear anything,
   !  0 - clear in EMIFE mode only
   !  1 - always clear)
   !  IWRT   - 1 - write and go, 0 - write and wait for user acknowledge
   !  -1 - dont write yet (EMIFE only)
   !  DNUM   - number of double precision numbers to include in message
   !  DVAL   - array containing numbers to include

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(1) :: clen, ival
   CHARACTER(1), DIMENSION(1) :: cval
   INTEGER :: i, onum
   INTEGER, DIMENSION(50) :: otyp
   REAL, DIMENSION(1) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxm

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ival(1) = -999
   rval(1) = -999.0
   clen(1) = 1
   cval(1) = " "
   onum = Dnum
   DO i = 1, onum
      otyp(i) = 3
   END DO

   CALL pmxtxm(Umesfl, Sclu, Sgrp, Maxlin, Scnini, onum, otyp, Iwrt, ival, rval, Dval, clen, cval)

END SUBROUTINE pmxtxd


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


SUBROUTINE pmxtxa(Umesfl, Sclu, Sgrp, Maxlin, Scnini, Iwrt, Cnum, Clen, Cval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal.
   !  It fills in values from CVAL whenever a delimeter is found.
   !  It prompts the user every MAXLIN lines to be sure its ok
   !  to continue.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Maxlin
   INTEGER, INTENT(IN) :: Scnini
   INTEGER, INTENT(IN) :: Iwrt
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Clen
   CHARACTER(1), DIMENSION(*), INTENT(IN) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing text to print
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  MAXLIN - maximum number of lines to print before more prompt
   !  SCNINI - screen initialization flag (-1 - dont clear anything,
   !  0 - clear in EMIFE mode only
   !  1 - always clear)
   !  IWRT   - 1 - write and go, 0 - write and wait for user acknowledge
   !  -1 - dont write yet (EMIFE only)
   !  CNUM   - number of character strings to include in message
   !  CLEN   - array of lengths of character strings
   !  CVAL   - array containing character strings to include

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64), DIMENSION(1) :: dval
   INTEGER :: i, onum
   INTEGER, DIMENSION(1) :: ival
   INTEGER, DIMENSION(50) :: otyp
   REAL, DIMENSION(1) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxm

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ival(1) = -999
   rval(1) = -999.0
   dval(1) = -999.0
   onum = Cnum
   DO i = 1, onum
      otyp(i) = 4
   END DO

   CALL pmxtxm(Umesfl, Sclu, Sgrp, Maxlin, Scnini, onum, otyp, Iwrt, ival, rval, dval, Clen, Cval)

END SUBROUTINE pmxtxa


SUBROUTINE pmxtxm(Umesfl, Sclu, Sgrp, Maxlin, Scnini, Onum, Otyp, Iwrt, Ival, Rval, Dval, Clen, &
      & Cval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a terminal.
   !  It fills in values from the IVAL, RVAL, DVAL and CVAL arrays
   !  whenever a delimeter is found.  It prompts the user every
   !  MAXLIN lines to be sure its ok to continue.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Maxlin
   INTEGER, INTENT(IN) :: Scnini
   INTEGER, INTENT(IN) :: Onum
   INTEGER, DIMENSION(Onum), INTENT(IN) :: Otyp
   INTEGER, INTENT(IN) :: Iwrt
   INTEGER, DIMENSION(*), INTENT(IN) :: Ival
   REAL, DIMENSION(*), INTENT(IN) :: Rval
   REAL(KIND=REAL64), DIMENSION(*), INTENT(IN) :: Dval
   INTEGER, DIMENSION(*), INTENT(IN) :: Clen
   CHARACTER(1), DIMENSION(*), INTENT(IN) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number for WDM file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  MAXLIN - maximum number of lines to print before more prompt
   !  SCNINI - screen initialization flag (-1 - dont clear anything,
   !  0 - clear in EMIFE mode only
   !  1 - always clear)
   !  ONUM   - number of variables to be added to the text
   !  OTYP   - array of types for variables to be added to the text
   !  IWRT   - 1 - write and go, 0 - write and wait for user acknowledge
   !  -1 - dont write yet (EMIFE only)
   !  IVAL   - array containing integers to include
   !  RVAL   - array containing reals to include
   !  DVAL   - array containing double precisions to include
   !  CLEN   - array of lengths of character strings
   !  CVAL   - array containing character strings to include

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ccnt, cont, dcnt, donfg, i, i1, i78, icnt, initfg, linit, lwrt, ocnt, olen, opos, &
         & rcnt
   CHARACTER(1), DIMENSION(1) :: delim
   CHARACTER(1), DIMENSION(78) :: txt

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL txmult, wmsgtt, zbldwr, ztxini

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i78 = 78
   ocnt = 1
   opos = 1
   donfg = 0
   icnt = 1
   rcnt = 1
   dcnt = 1
   ccnt = 1
   delim(1) = "&"

   IF (Scnini >= 0) THEN
      !     initialize the menu for EMIFE screen
      linit = 1
      CALL ztxini
   ELSE
      !     dont initialize menu for EMIFE
      linit = 0
   END IF

   initfg = 1
   Loop_1_1: DO
      !     get next record of text
      olen = i78
      CALL wmsgtt(Umesfl, Sclu, Sgrp, initfg, olen, txt, cont)
      initfg = 0

      !     look for delimeter within string to be printed
      CALL txmult(Onum, Otyp, Ival, Rval, Dval, Clen, Cval, delim, i78, ocnt, icnt, rcnt, dcnt, &
            & ccnt, opos, txt, cont, donfg)

      !     print this part of the line
      i = lenstr(i78, txt)
      !     build output screen
      IF (cont == 1) THEN
         !        building screen
         lwrt = -1
      ELSE
         !        screen complete
         lwrt = Iwrt
      END IF
      IF (i == 0) i = 1
      CALL zbldwr(i, txt, linit, lwrt, donfg)
      !     dont initialize next time through
      linit = 0

      IF (cont/=1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE pmxtxm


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
