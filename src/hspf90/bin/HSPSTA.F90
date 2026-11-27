SUBROUTINE hspsta(Iopt, Nopns, Last, Count, Opn, Omcode, Optno)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine to show run status for HSPF

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Nopns
   INTEGER, INTENT(IN) :: Last
   INTEGER, INTENT(IN) :: Count
   INTEGER, INTENT(IN) :: Opn
   INTEGER, INTENT(IN) :: Omcode
   INTEGER, INTENT(IN) :: Optno

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IOPT   - position to output
   !  NOPNS  - total number of operations
   !  LAST   - last time interval
   !  COUNT  - number of current time interval
   !  OPN    - number of current operation number
   !  OMCODE - code number of current operation
   !  OPTNO  - number for this operation

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   REAL(KIND=REAL64), SAVE :: binc, linc
   INTEGER, SAVE :: opct

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: bcur, lcur
   CHARACTER(1) :: cpct
   INTEGER :: ilen, opt, pct
   CHARACTER(12) :: ltxt
   CHARACTER(1), DIMENSION(12) :: txt

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(txt, ltxt)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hdmes3, updwin

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Count == 1 .AND. Opn == 1) THEN
      binc = float(1) / float(Last)
      linc = binc * (float(1) / float(Nopns))
      opct = 0
      ilen = 12
      opt = 1
      ltxt = "Executing"
      CALL updwin(opt, ilen, txt)
      opt = 2
      ltxt = "  Now    "
      CALL updwin(opt, ilen, txt)
      opt = 4
      ltxt = "Complete "
      CALL updwin(opt, ilen, txt)
   END IF
   bcur = float(Count - 1) * binc
   lcur = float(Opn - 1) * linc
   pct = INT(100 * (lcur + bcur), KIND=KIND(pct))
   IF (pct/=opct) THEN
      ilen = 1
      cpct = char(pct)
      CALL updwin(Iopt, ilen, cpct)
      IF (pct < 10) THEN
         WRITE(ltxt, 99001) pct

         !  + + + OUTPUT FORMATS + + +
         99001 FORMAT(i1, "%")
      ELSE IF (pct < 100) THEN
         WRITE(ltxt, 99002) pct
         99002 FORMAT(i2, "%")
      ELSE
         ltxt = "99%"
      END IF
      opt = 3
      CALL hdmes3(opt, ltxt)
   END IF
   opct = pct

END SUBROUTINE hspsta


SUBROUTINE hdmesc(Iopt, Messfl, Sclu, Sgrp, String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  put message with character string to output unit

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   CHARACTER(64), INTENT(IN) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IOPT   - position to output(not used in batch version)
   !  MESSFL - message file unit number
   !  SCLU   - screen cluster number
   !  SGRP   - screen message group
   !  STRING - character string to add to message

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(1) :: clen
   INTEGER :: i, i1, j, ofun
   CHARACTER(1), DIMENSION(256) :: strin1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL cvarar, pmxtfc, sccumv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   clen(1) = 64
   !  set cursor in right place
   i = 6
   j = 12
   CALL sccumv(i, j)

   !  convert character string to array
   CALL cvarar(clen(1), String, clen(1), strin1)
   !  send message to screen
   ofun = -1
   CALL pmxtfc(Messfl, ofun, Sclu, Sgrp, i1, clen, strin1)

END SUBROUTINE hdmesc


SUBROUTINE hdmesi(Iopt, Messfl, Sclu, Sgrp, I)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  put message with integer to output unit

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: I

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IOPT   - position to output(not used in batch version)
   !  MESSFL - message file unit number
   !  SCLU   - screen cluster number
   !  SGRP   - screen message group
   !  I      - integer value to add to message

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i1, j, k, ofun
   INTEGER, DIMENSION(1) :: ival

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtfi, sccumv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   ival(1) = I
   !  set cursor in right place
   k = 6
   j = 12
   CALL sccumv(k, j)

   !  send message to screen
   ofun = -1
   CALL pmxtfi(Messfl, ofun, Sclu, Sgrp, i1, ival)

END SUBROUTINE hdmesi


SUBROUTINE hdmest(Iopt, Messfl, Sclu, Sgrp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  write message file text to window

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IOPT   - position to output
   !  MESSFL - message file unit number
   !  SCLU   - screen cluster number
   !  SGRP   - screen message group

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cont, initfg, olen
   CHARACTER(1), DIMENSION(72) :: txt

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL updwin, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   initfg = 1
   olen = 72
   CALL wmsgtt(Messfl, Sclu, Sgrp, initfg, olen, txt, cont)

   CALL updwin(Iopt, olen, txt)

END SUBROUTINE hdmest


SUBROUTINE hdmes2(Iopt, Ktyp, Occur)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  write keyword to window

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Ktyp
   INTEGER, INTENT(IN) :: Occur

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IOPT    - position to output
   !  KTYP    - type of keyword
   !  OCCUR   - number of occurrences

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ilen
   CHARACTER(12) :: kname

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getknm, updwin

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL getknm(Ktyp, Occur, kname)

   ilen = 12
   CALL updwin(Iopt, ilen, kname)

END SUBROUTINE hdmes2


SUBROUTINE hdmes3(Iopt, Txt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  write text to window

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopt
   CHARACTER(*), INTENT(IN) :: Txt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IOPT    - position to output
   !  TXT     - text to write

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ilen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL updwin

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ilen = len(Txt)
   CALL updwin(Iopt, ilen, Txt)

END SUBROUTINE hdmes3


SUBROUTINE hdmesn(Iopt, Inum)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  write integer number to window

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Inum

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IOPT   - position to output
   !  INUM   - number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(6) :: cnum
   INTEGER :: ilen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL updwin

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   WRITE(cnum, 99001) Inum

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(i6)
   ilen = 6
   CALL updwin(Iopt, ilen, cnum)

END SUBROUTINE hdmesn


FUNCTION ckuser()
   IMPLICIT NONE(TYPE, EXTERNAL)
   INTEGER :: ckuser

   !  + + + PURPOSE + + +
   !  ckeck user status - 1 is cancel
   !  dummy for DOS version of HSPF

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ckuser = 0

END FUNCTION ckuser


SUBROUTINE updwin(Iopt, Ilen, Atxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  write status (nowait) to ms window
   !  dummy for DOS version of HSPF

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Ilen
   CHARACTER(1), INTENT(IN), DIMENSION(Ilen) :: Atxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IOPT    - position to output
   !  ILEN    - length of text to output
   !  ATXT    - text to output

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE updwin


SUBROUTINE sdelay(Hunsec)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  delay specified amount of time

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Hunsec

   !  + + + ARGUMENT DEFINITIONS + + +
   !  HUNSEC - hundredths of a second to delay

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE sdelay
