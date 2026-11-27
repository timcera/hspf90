!

SUBROUTINE pmxtfi(umesfl, funit, sclu, sgrp, inum, ival)
   USE, INTRINSIC :: iso_fortran_env, ONLY: real64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text form a message file to an output file.
   !  It fills in values from IVAL whenever a delimeter is found.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: umesfl
   INTEGER, INTENT(IN) :: funit
   INTEGER, INTENT(IN) :: sclu
   INTEGER, INTENT(IN) :: sgrp
   INTEGER, INTENT(IN) :: inum
   INTEGER, INTENT(IN), DIMENSION(inum) :: ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of message file containing text
   !  FUNIT  - Fortran unit number of output file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  INUM   - number of integers to include in message
   !  IVAL   - array containing integers to pe included in text

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(1), SAVE :: clen
   CHARACTER(1), DIMENSION(1), SAVE :: cval
   REAL(kind=real64), DIMENSION(1), SAVE :: dval
   INTEGER, DIMENSION(50), SAVE :: otyp
   REAL, DIMENSION(1), SAVE :: rval

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: onum

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA otyp, rval, dval, cval, clen/50*1, -999.0, -999.0, " ", 1/

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxf

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   onum = inum
   CALL pmxtxf(umesfl, funit, sclu, sgrp, onum, otyp, ival, rval, dval, clen, cval)

END SUBROUTINE pmxtfi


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


SUBROUTINE pmxtfc(umesfl, funit, sclu, sgrp, cnum, clen, cval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: real64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to an output file.
   !  It fills in values from CVAL whenever a delimeter is found.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: umesfl
   INTEGER, INTENT(IN) :: funit
   INTEGER, INTENT(IN) :: sclu
   INTEGER, INTENT(IN) :: sgrp
   INTEGER, INTENT(IN) :: cnum
   INTEGER, INTENT(IN), DIMENSION(cnum) :: clen
   CHARACTER(1), INTENT(IN), DIMENSION(*) :: cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of message file containing text
   !  FUNIT  - Fortran unit number of output file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  CNUM   - number of characters to include in message
   !  CLEN   - array of lengths of character strings
   !  CVAL   - array containing characters to be included in text

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   REAL(kind=real64), DIMENSION(1), SAVE :: dval
   INTEGER, DIMENSION(1), SAVE :: ival
   INTEGER, DIMENSION(50), SAVE :: otyp
   REAL, DIMENSION(1), SAVE :: rval

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: onum

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA otyp, ival, rval, dval/50*4, 999, -999.0, -999.0/

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxf

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   onum = cnum
   CALL pmxtxf(umesfl, funit, sclu, sgrp, onum, otyp, ival, rval, dval, clen, cval)

END SUBROUTINE pmxtfc


SUBROUTINE pmxtxf(umesfl, funit, sclu, sgrp, onum, otyp, ival, rval, dval, clen, cval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: real64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prints text from a message file to a user file.  It
   !  fills in values from IVAL, RVAL, DVAL, and CVAL arrays whenever
   !  a delimeter is found.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: umesfl
   INTEGER, INTENT(IN) :: funit
   INTEGER, INTENT(IN) :: sclu
   INTEGER, INTENT(IN) :: sgrp
   INTEGER, INTENT(IN) :: onum
   INTEGER, INTENT(IN), DIMENSION(onum) :: otyp
   INTEGER, INTENT(IN), DIMENSION(*) :: ival
   REAL, INTENT(IN), DIMENSION(*) :: rval
   REAL(kind=real64), INTENT(IN), DIMENSION(*) :: dval
   INTEGER, INTENT(IN), DIMENSION(*) :: clen
   CHARACTER(1), INTENT(IN), DIMENSION(*) :: cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of user's message file
   !  FUNIT  - Fortran unit number of output file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  ONUM   - number of variables to be added to the text
   !  OTYP   - array of types for variables to be added to text
   !  IVAL   - array containing integer values to include
   !  RVAL   - array containing real values to include
   !  DVAL   - array containing double precision values to include
   !  CLEN   - array of lengths of character strings to include
   !  CVAL   - array of character strings to include

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ccnt, cont, dcnt, donfg, i, i150, icnt, initfg, j, len, ocnt, olen, opos, rcnt
   CHARACTER(1), DIMENSION(1) :: delim
   CHARACTER(1), DIMENSION(150) :: txt

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL colset, prtstr, scprbf, txmult, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i150 = 150
   ocnt = 1
   opos = 1
   donfg = 0
   icnt = 1
   rcnt = 1
   dcnt = 1
   ccnt = 1
   delim(1) = "&"

   initfg = 1
   loop_1_1: DO
      !     get next record of text
      olen = i150
      CALL wmsgtt(umesfl, sclu, sgrp, initfg, olen, txt, cont)
      initfg = 0
      !     replace delimeters with values to be printed
      CALL txmult(onum, otyp, ival, rval, dval, clen, cval, delim, i150, ocnt, icnt, rcnt, dcnt, &
            & ccnt, opos, txt, cont, donfg)

      !     print this part of the text
      len = lenstr(i150, txt)
      IF (len == 0) len = 1
      IF (funit == -1) THEN
         !        write to standard output
         i = 7
         j = 0
         CALL colset(i, j)
         i = 0
         j = 1
         CALL scprbf(len, i, j, txt)
      ELSE
         !        write to file
         CALL prtstr(funit, len, txt)
      END IF
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE pmxtxf


SUBROUTINE pmxtft(messfl, funit, sclu, sgrp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Print text from a message file to an output file.  Maximum
   !  length of a line is 150 characters.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: funit
   INTEGER, INTENT(IN) :: sclu
   INTEGER, INTENT(IN) :: sgrp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of message file containing text
   !  FUNIT  - Fortran unit number of output file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(150) :: buff
   INTEGER :: cont, i, init, j, len

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL colset, scprbf, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   init = 1
   loop_1_1: DO
      !     get next line of text
      len = 150
      CALL wmsgtt(messfl, sclu, sgrp, init, len, buff, cont)
      init = 0
      IF (funit == -1) THEN
         !        write to standard output
         i = 7
         j = 0
         CALL colset(i, j)
         i = 0
         j = 1
         CALL scprbf(len, i, j, buff)
         !        write to file
      ELSE IF (len > 0) THEN
         !        write text
         WRITE(funit, 99001)(buff(i), i = 1, len)

         !        + + + OUTPUT FORMATS + + +
         99001 FORMAT(150A1)
      ELSE
         !        blank line
         WRITE(funit, 99002)
         99002 FORMAT(" ")
      END IF
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE pmxtft


SUBROUTINE txmult(onum, otyp, ival, rval, dval, clen, cval, delim, ilen, ocnt, icnt, rcnt, dcnt, &
      & ccnt, opos, txt, cont, donfg)
   USE, INTRINSIC :: iso_fortran_env, ONLY: real64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine fills in values from the IVAL, RVAL, DVAL, and
   !  CVAL arrays whenever a delimeter is found in TXT.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: onum
   INTEGER, INTENT(IN), DIMENSION(onum) :: otyp
   INTEGER, INTENT(IN), DIMENSION(*) :: ival
   REAL, INTENT(IN), DIMENSION(*) :: rval
   REAL(kind=real64), INTENT(IN), DIMENSION(*) :: dval
   INTEGER, INTENT(IN), DIMENSION(*) :: clen
   CHARACTER(1), INTENT(IN), DIMENSION(*) :: cval
   CHARACTER(1), INTENT(IN), DIMENSION(1) :: delim
   INTEGER, INTENT(IN) :: ilen
   INTEGER, INTENT(INOUT) :: ocnt
   INTEGER, INTENT(INOUT) :: icnt
   INTEGER, INTENT(INOUT) :: rcnt
   INTEGER, INTENT(INOUT) :: dcnt
   INTEGER, INTENT(INOUT) :: ccnt
   INTEGER, INTENT(INOUT) :: opos
   CHARACTER(1), INTENT(INOUT), DIMENSION(ilen) :: txt
   INTEGER, INTENT(INOUT) :: cont
   INTEGER, INTENT(INOUT) :: donfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ONUM   - number of variables to be output in text buffer
   !  OTYP   - array of variable types
   !  IVAL   - array of integer variables
   !  RVAL   - array of real variables
   !  DVAL   - array of double precision variables
   !  CLEN   - array of character variable lengths
   !  CVAL   - array of character variables
   !  DELIM  - character indicating where variable are to be placed in text
   !  OCNT   - current count of variables output in text buffer
   !  ICNT   - current count of integer variables output
   !  RCNT   - current count of real variables output
   !  DCNT   - current count of double precision variables output
   !  CCNT   - current count of character variables output
   !  OPOS   - position within character array of next character variable
   !  TXT    - current text buffer line
   !  CONT   - continue outputing text flag,
   !     0 - do not continue
   !     1 - continue
   !  DONFG  - flag indicating all variables put in text
   !     0 - not all variables in text
   !     1 - all variables in text

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(6), SAVE :: cnone
   INTEGER, SAVE :: i1

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(150) :: ctmp
   REAL(kind=real64) :: dtmp
   INTEGER :: ipos, j, just, jx, k, olen
   REAL :: rtmp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1, blnk, cnone/1, " ", "(", "n", "o", "n", "e", ")"/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, chrdel, chrins, decchr, dprchr, intchr, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   donfg = 0
   loop_1_1: DO
      k = strfnd(ilen, txt, i1, delim(1))
      IF (k > 0) THEN
         !        found delimeter
         IF (donfg == 0) THEN
            !           replace with next value
            IF (otyp(ocnt) == 1) THEN
               !              integer value
               IF (ival(icnt)/=-999) THEN
                  !                 put number to write into buffer
                  olen = 14
                  just = 1
                  CALL intchr(ival(icnt), olen, just, j, ctmp)
               ELSE
                  !                 put none into buffer
                  j = 6
                  CALL chrchr(j, cnone, ctmp)
               END IF
               icnt = icnt + 1
            ELSE IF (otyp(ocnt) == 2) THEN
               !              real value
               rtmp = abs(rval(rcnt) + 999)
               IF (rtmp > 1.0E-5) THEN
                  !                 put number to write into buffer
                  olen = 14
                  just = 1
                  CALL decchr(rval(rcnt), olen, just, j, ctmp)
               ELSE
                  !                 put none into buffer
                  j = 6
                  CALL chrchr(j, cnone, ctmp)
               END IF
               rcnt = rcnt + 1
            ELSE IF (otyp(ocnt) == 3) THEN
               !              double precision value
               dtmp = abs(dval(dcnt) + 999)
               IF (dtmp > 1.0E-5) THEN
                  !                 put number to write into buffer
                  olen = 14
                  just = 1
                  CALL dprchr(dval(dcnt), olen, just, j, ctmp)
               ELSE
                  !                 put none into buffer
                  j = 6
                  CALL chrchr(j, cnone, ctmp)
               END IF
               dcnt = dcnt + 1
            ELSE IF (otyp(ocnt) == 4) THEN
               !              character value
               j = clen(ccnt)
               CALL chrchr(j, cval(opos), ctmp)
               opos = opos + clen(ccnt)
               ccnt = ccnt + 1
            END IF
            CALL chrdel(ilen, k, txt(1))
            DO jx = 1, j
               ipos = k + jx - 1
               !               there's room to insert character
               IF (ipos <= ilen) CALL chrins(ilen, ipos, ctmp(jx), txt)
            END DO
            ocnt = ocnt + 1
            IF (ocnt > onum) donfg = 1
         ELSE
            !           delimeter found, but no more values, clear rest of line
            CALL zipc(ilen - k + 1, blnk, txt(k))
            !             stop printing
            IF (k == 1) cont = 0
         END IF
      END IF
      IF (donfg/=0 .OR. k <= 0) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE txmult
