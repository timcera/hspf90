!

SUBROUTINE hspsta(Iopt, Nopns, Last, Count, Opn, Omcode, Optno)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     routine to show run status for HSPF

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Iopt
   INTEGER(KIND=INT32), INTENT(IN) :: Nopns
   INTEGER(KIND=INT32), INTENT(IN) :: Last
   INTEGER(KIND=INT32), INTENT(IN) :: Count
   INTEGER(KIND=INT32), INTENT(IN) :: Opn
   INTEGER(KIND=INT32), INTENT(IN) :: Omcode
   INTEGER(KIND=INT32), INTENT(IN) :: Optno

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IOPT   - position to output(not used in CUI version
   !     NOPNS  - total number of options
   !     LAST   - last time interval
   !     COUNT  - number of current time interval
   !     OPN    - number of current operation number
   !     OMCODE - code number of current operation
   !     OPTNO  - number for this operation

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER(KIND=INT32), SAVE :: alen, apos, row, skip
   CHARACTER(1), DIMENSION(1), SAVE :: bk
   REAL, SAVE :: colwid
   INTEGER(KIND=INT32), SAVE :: i1, i2, i6, i78, just, scol
   CHARACTER(1), DIMENSION(6, 9), SAVE :: opnam
   CHARACTER(1), DIMENSION(33), SAVE :: wbuff1

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: ch1, ch2, ch3
   INTEGER(KIND=INT32) :: col1, iret, j, len, pos
   CHARACTER(78) :: obuff
   CHARACTER(1), DIMENSION(78) :: obuff1
   CHARACTER(33) :: wbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(obuff1, obuff), (wbuff1, wbuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1, i2, i6, i78, just, scol/1, 2, 6, 78, 0, 12/
   DATA wbuff1/"O", "P", "x", "x", "x", " ", "O", "F", "x", "x", "x", " ", " ", " ", "T", "I", &
         & "M", "E", " ", "P", "A", "D", "x", "x", "x", "x", " ", "O", "F", "x", "x", "x", "x"/
   DATA opnam, bk(1)/"P", "E", "R", "L", "N", "D", "I", "M", "P", "L", "N", "D", "R", "C", "H", &
         &"R", "E", "S", "C", "O", "P", "Y", " ", " ", "P", "L", "T", "G", "E", "N", "D", "I", "S",&
         &"P", "L", "Y", "D", "U", "R", "A", "N", "L", "G", "E", "N", "E", "R", " ", "M", "U", "T",&
         &"S", "I", "N", " "/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, intchr, xgtchr, zbldwr, zipc, zquiet, zwrscr, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !      WRITE(99,*) 'run stat:',COUNT,OPN

   CALL xgtchr(ch1, ch2, ch3)

   IF (Count == 1 .AND. Opn == 1) THEN
      !       determine how many lines to display
      CALL zquiet

      skip = (Nopns - 1) / 15 + 1
      !        IF (NOPNS .GT. 60) THEN
      !          SKIP= 5
      !        ELSE IF (NOPNS .GT. 45) THEN
      !          SKIP= 4
      !        ELSE IF (NOPNS .GT. 30) THEN
      !          SKIP= 3
      !        ELSE IF (NOPNS .GT. 15) THEN
      !          SKIP= 2
      !        ELSE
      !          SKIP= 1
      !        END IF
      !       determine column width
      colwid = 66.0 / float(Last)
      alen = INT(colwid, KIND=KIND(alen))
      !        WRITE (99,*) 'HSPSTA skip,last,colwid,alen',
      !     #                SKIP,LAST,COLWID,ALEN
      apos = 0
      row = 0
      IF (alen == 0) alen = 1
      !       clear screen
      CALL zbldwr(i1, bk(1), i1, i1, iret)
   END IF

   !     update where we are
   len = 3
   CALL intchr(Opn, len, just, j, wbuff1(3))
   CALL intchr(Nopns, len, just, j, wbuff1(9))
   len = 4
   CALL intchr(Count, len, just, j, wbuff1(23))
   CALL intchr(Last, len, just, j, wbuff1(30))
   CALL zwrscr(wbuff, i2, i2)

   IF (mod(Opn - 1, skip) == 0 .OR. Opn == 1) THEN
      !       make previous active section inactive
      !        WRITE (99,*) 'HSPSTA count,opn',COUNT,OPN
      IF (Count > 1 .OR. Opn > 1) THEN
         !         there was a previous active section to change
         CALL zipc(alen, ch1, obuff1(apos))
         !          WRITE (99,*) 'HSPSTA ch1,row,apos,alen',CH1,ROW,APOS,ALEN
         !          WRITE (99,*) 'HSPSTA obuff',OBUFF
         !          WRITE (99,*) 'HSPSTA obuff(apos:alen)',
         !     #                  OBUFF(APOS:ALEN+APOS)
         CALL zwrscr(obuff(apos:alen + apos - 1), row, apos + 1)
      END IF
      !       display this line
      row = 3 + (Opn - 1) / skip
      CALL zipc(i78, bk(1), obuff1)
      !       put operation name in buffer
      CALL chrchr(i6, opnam(1, Omcode), obuff1)
      !       put operation number in buffer
      len = 4
      CALL intchr(Optno, len, just, j, obuff1(7))
      !        WRITE (99,*) 'HSPSTA omcode,optno',OMCODE,OPTNO
      !        WRITE (99,*) 'HSPSTA obuff',OBUFF
      !       put completed portion in buffer
      col1 = INT((Count - 1) * colwid + scol, KIND=KIND(col1))
      len = col1 - scol
      IF (len > 64) len = 64
      IF (len > 0) CALL zipc(len, ch1, obuff1(scol))
      !        WRITE (99,*) 'HSPSTA colwid,count,scol,col1,len',
      !     #                COLWID,COUNT,SCOL,COL1,LEN
      !       write beginning of line and completed portion
      len = lenstr(i78, obuff1)
      IF (len < 12) len = 12
      !        WRITE (99,*) 'HSPSTA row,i2,len',ROW,I2,LEN
      !        WRITE (99,*) 'HSPSTA obuff',OBUFF
      !        WRITE (99,*) 'HSPSTA obuff(1:len)',OBUFF(1:LEN)
      CALL zwrscr(obuff(1:len), row, i2)
      apos = len + 1
      !       write active portion
      CALL zipc(alen, ch2, obuff1(apos))
      !        WRITE (99,*) 'HSPSTA ch2,row,apos,alen',CH2,ROW,APOS,ALEN
      !        WRITE (99,*) 'HSPSTA obuff',OBUFF
      !        WRITE (99,*) 'HSPSTA obuff(apos:alen)',
      !     #                OBUFF(APOS:ALEN)
      CALL zwrvdr(obuff(apos:apos + alen - 1), row, apos + 1)
      pos = apos + alen
      len = i78 - pos
      !        WRITE (99,*) 'HSPSTA pos,len',POS,LEN
      IF (len > 0) THEN
         CALL zipc(len, ch3, obuff1(pos))
         !         write remaining portion
         !          WRITE (99,*) 'HSPSTA ch3,row,pos',CH3,ROW,POS
         !          WRITE (99,*) 'HSPSTA obuff',OBUFF
         !          WRITE (99,*) 'HSPSTA obuff(pos:78)',OBUFF(POS:78)
         CALL zwrscr(obuff(pos:78), row, pos + 1)
      END IF
   END IF

END SUBROUTINE hspsta


SUBROUTINE hdmesc(Iopt, Messfl, Sclu, Sgrp, String)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     put message with character string to aide screen

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Iopt
   INTEGER(KIND=INT32), INTENT(IN) :: Messfl
   INTEGER(KIND=INT32), INTENT(IN) :: Sclu
   INTEGER(KIND=INT32), INTENT(IN) :: Sgrp
   CHARACTER(64), INTENT(IN) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IOPT   - position to output(not used in CUI version
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     SGRP   - screen message group
   !     STRING - character string to add to message

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32), DIMENSION(1) :: clen
   INTEGER(KIND=INT32) :: i1, i10
   CHARACTER(1), DIMENSION(64) :: strin1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL cvarar, pmxtxa

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i10 = 10
   clen(1) = 64

   !     convert character string to array
   CALL cvarar(clen(1), String, clen(1), strin1)
   !     send message to aide screen
   CALL pmxtxa(Messfl, Sclu, Sgrp, i10, i1, i1, i1, clen, strin1)

END SUBROUTINE hdmesc


SUBROUTINE hdmesi(Iopt, Messfl, Sclu, Sgrp, I)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     put message with integer to aide screen

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Iopt
   INTEGER(KIND=INT32), INTENT(IN) :: Messfl
   INTEGER(KIND=INT32), INTENT(IN) :: Sclu
   INTEGER(KIND=INT32), INTENT(IN) :: Sgrp
   INTEGER(KIND=INT32), INTENT(IN) :: I

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IOPT   - position to output(not used in CUI version
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     SGRP   - screen message group
   !     I      - integer value to add to message

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: i1, i10
   INTEGER(KIND=INT32), DIMENSION(1) :: ival

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i10 = 10
   ival(1) = I

   !     send message to aide screen
   CALL pmxtxi(Messfl, Sclu, Sgrp, i10, i1, i1, i1, ival)

END SUBROUTINE hdmesi


SUBROUTINE hdmest(Iopt, Messfl, Sclu, Sgrp)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     put message (text only) to aide screen

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Iopt
   INTEGER(KIND=INT32), INTENT(IN) :: Messfl
   INTEGER(KIND=INT32), INTENT(IN) :: Sclu
   INTEGER(KIND=INT32), INTENT(IN) :: Sgrp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IOPT   - position to output(not used in CUI version
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     SGRP   - screen message group

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: i, i1, i10

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pmxcnw

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i10 = 10

   !     send message to aide screen
   CALL pmxcnw(Messfl, Sclu, Sgrp, i10, i1, i1, i)

END SUBROUTINE hdmest


SUBROUTINE hdmes2(Iopt, Ktyp, Occur)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     put current operation or block to screen during interp

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Iopt
   INTEGER(KIND=INT32), INTENT(IN) :: Ktyp
   INTEGER(KIND=INT32), INTENT(IN) :: Occur

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IOPT    - position to output(not used in CUI version
   !     KTYP    - type of keyword
   !     OCCUR   - number of occurances

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: i, j
   CHARACTER(12) :: kname

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zcmdon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getknm, zwrscr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get this keyword
   CALL getknm(Ktyp, Occur, kname)

   i = 20
   IF (zcmdon(i) == 0) THEN
      !       quiet not on, no middle window
      i = 10
      j = 19
   ELSE
      !       quiet on, middle window on
      i = 7
      j = 19
   END IF
   !     write to screen
   CALL zwrscr(kname, i, j)

END SUBROUTINE hdmes2


SUBROUTINE hdmes3(Iopt, Tabnam)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     put current operation table name to screen during interp

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopt
   CHARACTER(12), INTENT(IN) :: Tabnam

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IOPT    - position to output(not used in CUI version
   !     TABNAM  - table name

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: i, j

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zcmdon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zwrscr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 20
   IF (zcmdon(i) == 0) THEN
      !       quiet not on, no middle window
      i = 10
      j = 38
   ELSE
      !       quiet on, middle window on
      i = 7
      j = 38
   END IF
   !     write to screen
   CALL zwrscr(Tabnam, i, j)

END SUBROUTINE hdmes3


SUBROUTINE hdmesn(Iopt, Optno)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     put current operation number to screen during interp

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iopt
   INTEGER, INTENT(IN) :: Optno

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IOPT   - position to output(not used in CUI version
   !     OPTNO  - operation number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(5) :: chrst1
   CHARACTER(5) :: coptno
   INTEGER(KIND=INT32) :: i, i1, i5, j, k

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zcmdon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, intchr, zwrscr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 20
   IF (zcmdon(i) == 0) THEN
      !       quiet not on, no middle window
      i = 10
      j = 32
   ELSE
      !       quiet on, middle window on
      i = 7
      j = 32
   END IF

   i1 = 1
   i5 = 5
   IF (Optno == 0) THEN
      coptno = "     "
   ELSE
      CALL intchr(Optno, i5, i1, k, chrst1)
      CALL carvar(i5, chrst1, i5, coptno)
   END IF
   !     write to screen
   CALL zwrscr(coptno, i, j)

END SUBROUTINE hdmesn


FUNCTION ckuser()
   IMPLICIT NONE(TYPE, EXTERNAL)
   INTEGER :: ckuser

   !  + + + PURPOSE + + +
   !     ckeck user status - dummy for CUI version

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


SUBROUTINE sdelay(Hunsec)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  delay specified amount of time - dummy for batch version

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
