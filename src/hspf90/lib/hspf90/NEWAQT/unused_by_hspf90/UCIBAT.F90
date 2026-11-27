!

SUBROUTINE addbat(Messfl, Sclu, Tgrp, Idno, Iprmpt, Tname, Srec, Erec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Tgrp
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(IN) :: Iprmpt
   CHARACTER(12), INTENT(IN) :: Tname
   INTEGER, INTENT(OUT) :: Srec
   INTEGER, INTENT(OUT) :: Erec
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(30) :: apos, flen, idef, imax, imin, scol
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(3), SAVE :: cblnk, cstr
   CHARACTER(80) :: chstr, ucibf
   CHARACTER(1), DIMENSION(80) :: chstr1
   CHARACTER(1), DIMENSION(30) :: ftyp
   CHARACTER(1), DIMENSION(2) :: hbext
   CHARACTER(1), DIMENSION(78, 5) :: hdrbuf
   INTEGER :: i, i0, i1, i12, i3, i78, im1, ipos, j, key, nflds, nmhdrw, retcod, tmpid
   REAL, DIMENSION(30) :: rdef, rmax, rmin
   INTEGER, EXTERNAL :: strfnd
   CHARACTER(1), DIMENSION(78) :: tmpbuf
   CHARACTER(1), DIMENSION(12) :: tnmbuf
   EXTERNAL chrchr, cvarar, getse, getuci, putkwd, putuci, wmsgtx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     create a block if it does not exist, return starting and
   !     ending records of created block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - cluster number of screen messages
   !     TGRP   - group number of table
   !     IDNO   - id number for this block
   !     IPRMPT - flag to prompt user with question (1-ask,0-just do it)
   !     SREC   - starting record of new block
   !     EREC   - ending record of new block
   !     TNAME  - name of table to add

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cstr/"*", "*", "*"/
   DATA cblnk/" ", " ", " "/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   im1 = -1
   i1 = 1
   i3 = 3
   i12 = 12
   i78 = 78
   blnk = " "

   IF (Iprmpt >= 0) THEN
      !       figure out where to put it
      tmpid = Idno
      Loop_1_1: DO
         IF (tmpid > 1) THEN
            tmpid = tmpid - 1
            CALL getse(tmpid, i1, Srec, Erec)
         END IF
         IF (Srec/=0 .OR. tmpid <= 1) THEN
            !         only found run keyword, want new block after srec
            IF (tmpid == 1) Erec = Srec
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   !     build table header
   WRITE(ucibf, 99002) Tname
   99002 FORMAT(a12)
   !     need to start this table after erec
   key = Erec
   CALL putuci(ucibf, i0, key)
   !     get next record number
   CALL getuci(i0, key, ucibf)
   Srec = key

   !     put header lines for this table
   !     get this tables format info
   CALL wmsgtx(Messfl, Sclu, Tgrp, nflds, scol, flen, ftyp, apos, imin, imax, idef, rmin, rmax, &
         & rdef, nmhdrw, hdrbuf, retcod)
   DO i = 1, nmhdrw
      !       need to move header over cuz 0th field not to go on uci file
      j = 75
      CALL chrchr(j, hdrbuf(4, i), tmpbuf(1))
      CALL chrchr(j, tmpbuf(1), hdrbuf(1, i))
      hdrbuf(76, i) = " "
      hdrbuf(77, i) = " "
      hdrbuf(78, i) = " "
      IF (strfnd(i78, hdrbuf(1, i), i3, cstr) == 0) THEN
         !         no comment string found, add one
         ipos = strfnd(i78, hdrbuf(1, i), i3, cblnk)
         CALL chrchr(i3, cstr, hdrbuf(ipos, i))
      END IF
      hbext(1) = blnk
      hbext(2) = blnk
      WRITE(ucibf, 99001)(hdrbuf(j, i), j = 1, 78), hbext

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(80A1)
      CALL putuci(ucibf, im1, key)
      !       get next record number
      CALL getuci(im1, key, ucibf)
   END DO

   IF (Iprmpt == 1) THEN
      !       user asked for this block, put one line
      ucibf = " "
      CALL putuci(ucibf, i0, key)
      !       get next record number
      CALL getuci(i0, key, ucibf)
   END IF
   !     put end table header
   WRITE(ucibf, 99003) Tname
   99003 FORMAT("END ", a12)
   CALL putuci(ucibf, i0, key)
   !     get next record number
   CALL getuci(i0, key, ucibf)
   Erec = key

   !     data structure needs to know that this block now exists
   CALL cvarar(i12, Tname, i12, tnmbuf)
   CALL putkwd(i1, Idno, tnmbuf, Srec, Erec, retcod)

END SUBROUTINE addbat


SUBROUTINE delblk(Idno)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Idno
   !
   ! Local variable declarations
   !
   INTEGER :: erec, i, i1, key, savkey, srec
   CHARACTER(80) :: ucibf
   EXTERNAL deluci, getse, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete this block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IDNO   - id number for this block

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   CALL getse(Idno, i1, srec, erec)
   key = srec
   CALL deluci(key)
   i = -2
   Loop_1_1: DO
      !     delete all remaining records from this block
      CALL getuci(i, key, ucibf)
      savkey = key
      CALL deluci(key)
      IF (savkey == erec) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE delblk


SUBROUTINE comuci(Key, Ucibf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Key
   CHARACTER(80) :: Ucibf
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(3), SAVE :: cblnk, cmnt
   INTEGER :: i3, i80, ipos
   CHARACTER(1), DIMENSION(80) :: ibuf1
   INTEGER, EXTERNAL :: strfnd
   EXTERNAL carvar, chrchr, comkey, cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Comment out a uci line

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     KEY    - record to comment

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cmnt/"*", "*", "*"/
   DATA cblnk/" ", " ", " "/

   !     + + + END SPECIFICATIONS + + +

   i3 = 3
   i80 = 80
   CALL cvarar(i80, Ucibf, i80, ibuf1)

   !     want to comment this record
   IF (strfnd(i80, ibuf1, i3, cmnt) == 0) THEN
      !       no comment string found, add one
      ipos = strfnd(i80, ibuf1, i3, cblnk)
      CALL chrchr(i3, cmnt, ibuf1(ipos))
      !       change record type in in-memory uci
      CALL comkey(Key)
   END IF

   CALL carvar(i80, ibuf1, i80, Ucibf)

END SUBROUTINE comuci


SUBROUTINE chkadj(Messfl, Sclu, Sgrp, Srtflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER, INTENT(OUT) :: Srtflg
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(30) :: apos, flen, idef, imax, imin, scol
   CHARACTER(1), DIMENSION(30) :: ftyp
   CHARACTER(1), DIMENSION(78, 5) :: hdrbuf
   INTEGER :: nflds, nmhdrw, retcod
   REAL, DIMENSION(30) :: rdef, rmax, rmin
   EXTERNAL wmsgtx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check to see if nessessary to adjust the length of an
   !     80 character string to 78 characters for edit screen

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - cluster number
   !     SGRP   - group number for screen to check
   !     SRTFLG - shorten flag, zero if not needed

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL wmsgtx(Messfl, Sclu, Sgrp, nflds, scol, flen, ftyp, apos, imin, imax, idef, rmin, rmax, &
         & rdef, nmhdrw, hdrbuf, retcod)
   IF (flen(1) == 4 .OR. flen(1) == 8) THEN
      !       need to remove two characters from this string
      Srtflg = 1
   ELSE
      Srtflg = 0
   END IF

END SUBROUTINE chkadj


SUBROUTINE adjlen(Adjflg, Strg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Adjflg
   CHARACTER(80), INTENT(INOUT) :: Strg
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   CHARACTER(80) :: tmp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     adjust the length of an 80 character string to
   !     78 characters for edit screen

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ADJFLG - shorten(0) or lengthen(1) flag
   !     STRG   - character string to adjust

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Adjflg == 0) THEN
      !       need to remove two characters from this string
      READ(Strg, 99001, ERR=50) i, j

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(2I5)
      !       numeric, remove 1 and 6
      tmp = Strg(2:5) // Strg(7:80) // "  "
      GOTO 200
      !         not number, remove 9 and 10
      50 tmp = Strg(1:8) // Strg(11:80) // "  "
   ELSE IF (Adjflg == 1) THEN
      !       need to add two characters to this string
      READ(Strg, 99002, ERR=100) i, j
      99002 FORMAT(2I4)
      !       numeric, add at 1 and 6
      tmp = " " // Strg(1:4) // " " // Strg(5:78)
      GOTO 200
      !         not number, add at 9 and 10
      100 tmp = Strg(1:8) // "  " // Strg(9:78)
   END IF

   200 Strg = tmp

END SUBROUTINE adjlen


SUBROUTINE getdep(Depsum)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(INOUT) :: Depsum
   !
   ! Local variable declarations
   !
   INTEGER :: erec, i0, i1, id, key, srec
   REAL :: rtmp
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci, rngchk
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get sum of deepfr values to set subjective parm in expert sys

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DEPSUM - sum of deepfr values from perlnd

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   Depsum = 0.0
   id = 1012
   CALL getse(id, i1, srec, erec)
   IF (srec/=0) THEN
      !       some records exist in this table
      key = srec
      CALL getuci(i0, key, ucibf)
      Loop_1_1: DO
         READ(ucibf(51:60), 99001) rtmp

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(f10.3)
         Depsum = Depsum + rtmp
         CALL rngchk(i1, key, ucibf)
         CALL getuci(i0, key, ucibf)
         IF (key == erec) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE getdep


SUBROUTINE addopb(Idno, Tname, Srec, Erec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Idno
   CHARACTER(12) :: Tname
   INTEGER, INTENT(INOUT) :: Srec
   INTEGER, INTENT(INOUT) :: Erec
   !
   ! Local variable declarations
   !
   INTEGER :: i0, i1, i12, im2, key, retcod, tmpid
   CHARACTER(1), DIMENSION(12) :: tnmbuf
   CHARACTER(80) :: ucibf
   EXTERNAL cvarar, getse, getuci, putkwd, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add an operation-type block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IDNO   - id number for this block
   !     TNAME  - name of table to add
   !     SREC   - starting record of new block
   !     EREC   - ending record of new block

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   im2 = -2
   i12 = 12

   !     figure out where to put it
   tmpid = Idno
   Loop_1_1: DO
      IF (tmpid > 1) THEN
         tmpid = tmpid - 1
         CALL getse(tmpid, i1, Srec, Erec)
      END IF
      IF (Srec/=0 .OR. tmpid <= 1) THEN
         !       only found run keyword, want new block after srec
         IF (tmpid == 1) Erec = Srec

         !     put blank line
         ucibf = " "
         key = Erec
         CALL putuci(ucibf, im2, key)
         !     get next record number
         CALL getuci(im2, key, ucibf)

         !     build table header
         WRITE(ucibf, 99001) Tname

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(a12)
         !     need to start this table after erec
         CALL putuci(ucibf, i0, key)
         !     get next record number
         CALL getuci(i0, key, ucibf)
         Srec = key

         !     put end table header
         WRITE(ucibf, 99002) Tname
         99002 FORMAT("END ", a12)
         CALL putuci(ucibf, i0, key)
         !     get next record number
         CALL getuci(i0, key, ucibf)
         Erec = key

         !     put blank line
         ucibf = " "
         CALL putuci(ucibf, im2, key)

         !     data structure needs to know that this block now exists
         CALL cvarar(i12, Tname, i12, tnmbuf)
         CALL putkwd(i1, Idno, tnmbuf, Srec, Erec, retcod)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE addopb


SUBROUTINE addfil(Fname, Ifun)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(64), INTENT(IN) :: Fname
   INTEGER, INTENT(INOUT) :: Ifun
   !
   ! Local variable declarations
   !
   INTEGER :: blid, erec, found, i0, i1, iunit, key, srec
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci, preuci, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a file to the files block with this unit number

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FNAME  - name of file
   !     IFUN   - unit number to use, if this number is already used returns
   !              number actually used

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   blid = 12
   CALL getse(blid, i1, srec, erec)

   IF (srec/=0) THEN
      !       look through each record of files block
      50 key = srec
      CALL getuci(i0, key, ucibf)
      found = 0
      Loop_1_1: DO
         !           look at starting number for this record
         READ(ucibf, 99001) iunit

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(8X, i5, 67X)
         !             this number is already used
         IF (iunit == Ifun) found = 1
         !           get next record
         CALL getuci(i0, key, ucibf)
         IF (key == erec .OR. found/=0) THEN
            !           try next unit number
            IF (found == 1) Ifun = Ifun + 1
            IF (found == 1) GOTO 50
            !       found a unit number to use
            CALL preuci(key)
            WRITE(ucibf, 99002) Ifun, Fname

            !     + + + OUTPUT FORMATS + + +
            99002 FORMAT(8X, i5, 3X, a64)
            CALL putuci(ucibf, i1, key)
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE addfil


SUBROUTINE gfilnm(Ifun, Fname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ifun
   CHARACTER(64), INTENT(OUT) :: Fname
   !
   ! Local variable declarations
   !
   INTEGER :: blid, erec, found, i0, i1, iunit, key, srec
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get a file name from the files block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IFUN   - unit number
   !     FNAME  - name of file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   blid = 12
   CALL getse(blid, i1, srec, erec)

   found = 0
   IF (srec/=0) THEN
      !       look through each record of files block
      key = srec
      CALL getuci(i0, key, ucibf)
      Loop_1_1: DO
         !         look at starting number for this record
         READ(ucibf, 99001) iunit, Fname

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(8X, i5, 3X, a64)
         !           found this number
         IF (iunit == Ifun) found = 1
         !         get next record
         CALL getuci(i0, key, ucibf)
         IF (key == erec .OR. found/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   !       this file was not found
   IF (found == 0) Fname = " "

END SUBROUTINE gfilnm


SUBROUTINE pfilnm(Ifun, Fname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ifun
   CHARACTER(64), INTENT(IN) :: Fname
   !
   ! Local variable declarations
   !
   INTEGER :: blid, erec, found, i0, i1, iunit, key, srec
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci, repuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put a file name to the files block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IFUN   - unit number
   !     FNAME  - name of file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   blid = 12
   CALL getse(blid, i1, srec, erec)

   IF (srec/=0) THEN
      !       look through each record of files block
      key = srec
      CALL getuci(i0, key, ucibf)
      found = 0
      Loop_1_1: DO
         !         look at starting number for this record
         READ(ucibf, 99001) iunit

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(8X, i5, 67X)
         IF (iunit == Ifun) THEN
            !           found this number
            found = 1
            WRITE(ucibf, 99002) Ifun, Fname

            !     + + + OUTPUT FORMATS + + +
            99002 FORMAT(8X, i5, 3X, a64)
            CALL repuci(key, ucibf)
         END IF
         !         get next record
         CALL getuci(i0, key, ucibf)
         IF (key == erec .OR. found/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE pfilnm


SUBROUTINE delfil(Ifun)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ifun
   !
   ! Local variable declarations
   !
   INTEGER :: blid, erec, found, i0, i1, iunit, key, srec
   CHARACTER(80) :: ucibf
   EXTERNAL deluci, getse, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete a file from the files block with this unit number

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IFUN   - unit number

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   blid = 12
   CALL getse(blid, i1, srec, erec)

   IF (srec/=0) THEN
      !       look through each record of files block
      key = srec
      CALL getuci(i0, key, ucibf)
      found = 0
      Loop_1_1: DO
         !         look at starting number for this record
         READ(ucibf, 99001) iunit

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(8X, i5, 67X)
         IF (iunit == Ifun) THEN
            !           yes, this is the one we want
            CALL deluci(key)
            found = 1
         END IF
         !         get next record
         CALL getuci(i0, key, ucibf)
         IF (key == erec .OR. found/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE delfil


SUBROUTINE getml(Idtype, Mlno)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Idtype
   INTEGER, INTENT(INOUT) :: Mlno
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(9), SAVE :: cmass
   INTEGER :: comkey, confil, erec, i, i0, i1, i12, i2, i80, i9, id, ikeep, im1, iprob, itmp, j, &
         & key, mcnt, ncons, preend, retcod, srec, tmpid, tmpkey
   CHARACTER(1), DIMENSION(80) :: ibuf1
   INTEGER, DIMENSION(50) :: mltbid
   REAL :: rarea
   INTEGER, EXTERNAL :: strfnd
   CHARACTER(80) :: tmpbf, ucibf
   CHARACTER(12) :: tname
   CHARACTER(1), DIMENSION(12) :: tnmbuf
   EXTERNAL cvarar, getse, getuci, preuci, putkwd, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Get a mass-link id number for a particular operation combination,
   !     add it if one does not exist

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IDTYPE - mass link type
   !              1 - perlnd to bmprac
   !              2 - implnd to bmprac
   !              3 - bmprac to rchres
   !              4 - perlnd to report
   !              5 - implnd to report
   !              6 - rchres to report (pos)
   !              7 - bmprac to report
   !              8 - perlnd to rchres
   !              9 - implnd to rchres
   !             10 - rchres to rchres
   !             11 - rchres to report (neg)
   !     MLNO   - number corresponding to this mass link type

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cmass/"M", "A", "S", "S", "-", "L", "I", "N", "K"/
   99006 FORMAT(a80)

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i9 = 9
   i80 = 80
   im1 = -1

   mcnt = 0
   Mlno = 0
   !     does the mass-link block exist?
   id = 11
   CALL getse(id, i1, srec, erec)
   preend = erec
   CALL preuci(preend)
   IF (srec > 0) THEN
      !       at least one mass-link table exists
      key = srec
      Loop_1_1: DO
         !         look at records in in-memory uci for start and end of table
         CALL getuci(i0, key, ucibf)
         CALL cvarar(i80, ucibf, i80, ibuf1)
         IF (strfnd(i9, ibuf1(3), i9, cmass) > 0) THEN
            !           found beginning of a mass-link table
            mcnt = mcnt + 1
            READ(ucibf, 99001) itmp
            mltbid(mcnt) = itmp
            CALL getuci(i0, key, ucibf)
            IF (Idtype == 1) THEN
               !             1 - perlnd to bmprac
               IF (ucibf(1:6) == "PERLND" .AND. ucibf(44:49) == "BMPRAC") Mlno = itmp
            ELSE IF (Idtype == 2) THEN
               !             2 - implnd to bmprac
               IF (ucibf(1:6) == "IMPLND" .AND. ucibf(44:49) == "BMPRAC") Mlno = itmp
            ELSE IF (Idtype == 3) THEN
               !             3 - bmprac to rchres
               IF (ucibf(1:6) == "BMPRAC" .AND. ucibf(44:49) == "RCHRES") Mlno = itmp
            ELSE IF (Idtype == 4) THEN
               !             4 - perlnd to report
               IF (ucibf(1:6) == "PERLND" .AND. ucibf(44:49) == "REPORT") Mlno = itmp
            ELSE IF (Idtype == 5) THEN
               !             5 - implnd to report
               IF (ucibf(1:6) == "IMPLND" .AND. ucibf(44:49) == "REPORT") Mlno = itmp
            ELSE IF (Idtype == 6) THEN
               !             6 - rchres to report (pos)
               IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "REPORT") THEN
                  READ(ucibf, 99003) rarea
                  IF (rarea > -1.0E-6) Mlno = itmp
               END IF
            ELSE IF (Idtype == 7) THEN
               !             7 - bmprac to report
               IF (ucibf(1:6) == "BMPRAC" .AND. ucibf(44:49) == "REPORT") Mlno = itmp
            ELSE IF (Idtype == 8) THEN
               !             8 - perlnd to rchres
               IF (ucibf(1:6) == "PERLND" .AND. ucibf(44:49) == "RCHRES") Mlno = itmp
            ELSE IF (Idtype == 9) THEN
               !             9 - implnd to rchres
               IF (ucibf(1:6) == "IMPLND" .AND. ucibf(44:49) == "RCHRES") Mlno = itmp
            ELSE IF (Idtype == 10) THEN
               !             10 - rchres to rchres
               IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "RCHRES") Mlno = itmp
            ELSE IF (Idtype == 11) THEN
               !             11 - rchres to report (neg)
               IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "REPORT") THEN
                  READ(ucibf, 99003) rarea
                  IF (rarea < 0.0) Mlno = itmp
               END IF
            END IF
         END IF
         !         look ahead one record for end of block
         tmpkey = key
         CALL getuci(i0, tmpkey, tmpbf)
         IF (tmpkey == erec .OR. tmpkey == preend .OR. Mlno/=0) EXIT Loop_1_1
      END DO Loop_1_1
      !       does not find end of ml block correctly!!!
   ELSE
      !       no mass link block exists, add it
      tmpid = id
      Loop_1_2: DO
         IF (tmpid > 1) THEN
            tmpid = tmpid - 1
            CALL getse(tmpid, i1, srec, erec)
         END IF
         IF (srec/=0 .OR. tmpid <= 1) THEN
            !         only found run keyword, want new block after srec
            IF (tmpid == 1) erec = srec
            !       need to start this table after erec
            key = erec
            ucibf = "MASS-LINK"
            CALL putuci(ucibf, i0, key)
            !       get next record number
            CALL getuci(i0, key, ucibf)
            srec = key
            !       put end table header
            ucibf = "END MASS-LINK"
            CALL putuci(ucibf, i0, key)
            !       get next record number
            CALL getuci(i0, key, ucibf)
            erec = key
            !       data structure needs to know that this block now exists
            tname = "MASS-LINK   "
            CALL cvarar(i12, tname, i12, tnmbuf)
            CALL putkwd(i1, id, tnmbuf, srec, erec, retcod)
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

   IF (Mlno == 0) THEN
      !       need to add a mass-link
      IF (mcnt == 0) THEN
         Mlno = 1
      ELSE
         Loop_1_3: DO
            !         find a valid number
            Mlno = Mlno + 1
            iprob = 0
            DO i = 1, mcnt
               !               problem, not unique number
               IF (mltbid(i) == Mlno) iprob = 1
            END DO
            IF (iprob == 0) EXIT Loop_1_3
         END DO Loop_1_3
      END IF
      !       have a valid number
      key = srec
      WRITE(ucibf, 99004) Mlno

      !     + + + OUTPUT FORMATS + + +
      99004 FORMAT("  MASS-LINK    ", i5)
      CALL putuci(ucibf, i0, key)
      comkey = key

      IF (Idtype == 4 .OR. Idtype == 5 .OR. Idtype == 6 .OR. Idtype == 7 .OR. Idtype == 11) THEN
         !         will want to add some text to the mass link
         !         try to open cons file
         confil = 91
         OPEN(UNIT = confil, FILE="repcon.inp", STATUS="OLD", ERR=50)
         READ(confil, 99001) ncons
         DO j = 1, ncons
            !           read each line of constituents
            READ(confil, 99002) tmpbf
         END DO
         DO
            READ(confil, 99002, END=20) ucibf
            ikeep = 0
            IF (Idtype == 4) THEN
               !             4 - perlnd to report
               IF (ucibf(1:6) == "PERLND" .AND. ucibf(44:49) == "REPORT") ikeep = 1
            ELSE IF (Idtype == 5) THEN
               !             5 - implnd to report
               IF (ucibf(1:6) == "IMPLND" .AND. ucibf(44:49) == "REPORT") ikeep = 1
            ELSE IF (Idtype == 6) THEN
               !             6 - rchres to report (pos)
               IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "REPORT") THEN
                  READ(ucibf, 99003) rarea
                  IF (rarea > -1.0E-6) ikeep = 1
               END IF
            ELSE IF (Idtype == 7) THEN
               !             7 - bmprac to report
               IF (ucibf(1:6) == "BMPRAC" .AND. ucibf(44:49) == "REPORT") ikeep = 1
            ELSE IF (Idtype == 11) THEN
               !             11 - rchres to report (neg)
               IF (ucibf(1:6) == "RCHRES" .AND. ucibf(44:49) == "REPORT") THEN
                  READ(ucibf, 99003) rarea
                  IF (rarea < 0.0) ikeep = 1
               END IF
            END IF
            IF (ikeep == 1) THEN
               !             write this record to uci
               CALL getuci(i0, key, tmpbf)
               CALL putuci(ucibf, i0, key)
            END IF
         END DO
         20 CLOSE(UNIT = confil)
         !         continue here if file does not exist
      END IF

      !        IF (IDTYPE.EQ.1 .OR. IDTYPE.EQ.2 .OR. IDTYPE.EQ.3) THEN
      !          UCIBF = 'DEFAULT MASS-LINK RECORDS'
      !          CALL GETUCI (I0,
      !     M                 KEY,
      !     O                 TMPBF)
      !          CALL PUTUCI (UCIBF,I0,KEY)
      !        END IF

      !       put end mass-link
      !       get next record number
      50 CALL getuci(i0, key, ucibf)
      WRITE(ucibf, 99005) Mlno
      99005 FORMAT("  END MASS-LINK", i5)
      CALL putuci(ucibf, i0, key)

      !       now put comment headers
      key = comkey
      !       get next record number
      CALL getuci(i0, key, ucibf)
      ucibf = "<Name>            <Name> x x<-factor->strg " // &
            &"<Name>                <Name> x x  ***"
      CALL putuci(ucibf, im1, key)
      ucibf = "<-Volume-> <-Grp> <-Member-><--Mult-->Tran " // &
            &"<-Target vols> <-Grp> <-Member->  ***"
      CALL putuci(ucibf, im1, key)

      !         will want to add default mass link for bmprac
      IF (Idtype == 1 .OR. Idtype == 2 .OR. Idtype == 3) Mlno = -1 * Mlno

   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(12X, i8)
   99002 FORMAT(a80)
   99003 FORMAT(28X, f10.3, 42X)

END SUBROUTINE getml


SUBROUTINE defml(Idtype, Mlno)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Idtype
   INTEGER, INTENT(IN) :: Mlno
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(9), SAVE :: cmass
   INTEGER :: copye, copyid, copyk, copyno, erec, i0, i1, i80, i9, id, im1, itmp, key, newk, &
         & preend, srec, tmpkey
   CHARACTER(1), DIMENSION(80) :: ibuf1
   INTEGER, EXTERNAL :: strfnd
   CHARACTER(80) :: tmpbf, ucibf
   EXTERNAL cvarar, getml, getse, getuci, preuci, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Default a mass-link for a bmp operation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IDTYPE - mass link type
   !              1 - perlnd to bmprac
   !              2 - implnd to bmprac
   !              3 - bmprac to rchres
   !     MLNO   - mass link number to default

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cmass/"M", "A", "S", "S", "-", "L", "I", "N", "K"/

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i0 = 0
   i1 = 1
   i9 = 9
   i80 = 80

   IF (Idtype == 1) THEN
      !       defaulting perlnd to bmprac, copy from perlnd to rchres
      copyid = 8
   ELSE IF (Idtype == 2) THEN
      !       defaulting implnd to bmprac, copy from implnd to rchres
      copyid = 9
   ELSE IF (Idtype == 3) THEN
      !       defaulting bmprac to rchres, simple default
      copyid = 10
   END IF

   !     get the mass link id from which to copy
   CALL getml(copyid, copyno)

   copyk = 0
   copye = 0
   IF (copyno > 0) THEN
      !       locate start of masslink to copy from
      !       does the mass-link block exist?
      id = 11
      CALL getse(id, i1, srec, erec)
      preend = erec
      CALL preuci(preend)
      IF (srec > 0) THEN
         !         at least one mass-link table exists
         key = srec
         Loop_1_1: DO
            !           look at records in in-memory uci for start and end of table
            CALL getuci(i0, key, ucibf)
            CALL cvarar(i80, ucibf, i80, ibuf1)
            IF (strfnd(i9, ibuf1(3), i9, cmass) > 0) THEN
               !             found beginning of a mass-link table
               IF (copyk == 0) THEN
                  READ(ucibf, 99001) itmp
                  !                 this is the one were looking for
                  IF (itmp == copyno) copyk = key
               ELSE IF (copye == 0) THEN
                  copye = key
                  CALL preuci(copye)
                  CALL preuci(copye)
               END IF
            END IF
            !           look ahead one record for end of block
            tmpkey = key
            CALL getuci(i0, tmpkey, tmpbf)
            IF (tmpkey == erec .OR. tmpkey == preend) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF

   IF (copyk > 0) THEN
      !       found key to copy from, find key to copy to
      newk = 0
      IF (Mlno > 0) THEN
         !         locate start of new mass link
         !         does the mass-link block exist?
         id = 11
         CALL getse(id, i1, srec, erec)
         preend = erec
         CALL preuci(preend)
         IF (srec > 0) THEN
            !           at least one mass-link table exists
            key = srec
            Loop_1_2: DO
               !             look at records in in-memory uci for start and end of table
               CALL getuci(i0, key, ucibf)
               CALL cvarar(i80, ucibf, i80, ibuf1)
               IF (strfnd(i9, ibuf1(3), i9, cmass) > 0) THEN
                  !               found beginning of a mass-link table
                  READ(ucibf, 99001) itmp
                  !                 this is the one were looking for
                  IF (itmp == Mlno) newk = key
               END IF
               !             look ahead one record for end of block
               tmpkey = key
               CALL getuci(i0, tmpkey, tmpbf)
               IF (tmpkey == erec .OR. tmpkey == preend) EXIT Loop_1_2
            END DO Loop_1_2
         END IF
      END IF
   END IF

   IF (newk > 0 .AND. copyk > 0) THEN
      !       found start of each masslink, go ahead and copy
      CALL getuci(im1, newk, tmpbf)
      CALL getuci(im1, newk, tmpbf)
      Loop_1_3: DO
         CALL getuci(i0, copyk, ucibf)
         IF (copyk/=copye) THEN
            !           modify this record as appropriate
            IF (Idtype == 1 .OR. Idtype == 2) THEN
               tmpbf = ucibf(1:43) // "BMPRAC" // ucibf(50:80)
               IF (ucibf(66:71) == "OXIF  ") THEN
                  tmpbf(66:71) = "IOX   "
               ELSE IF (ucibf(66:71) == "NUIF1 ") THEN
                  tmpbf(66:71) = "IDNUT "
               ELSE IF (ucibf(66:71) == "PKIF  ") THEN
                  tmpbf(66:71) = "IPLK  "
               END IF
            ELSE IF (Idtype == 3) THEN
               tmpbf = "BMPRAC" // ucibf(7:80)
            END IF
            CALL putuci(tmpbf, i0, newk)
            CALL getuci(i0, newk, tmpbf)
         END IF
         IF (copyk == copye) EXIT Loop_1_3
      END DO Loop_1_3
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(12X, i8)

END SUBROUTINE defml


SUBROUTINE delml(Mlno)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mlno
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(3), SAVE :: cend
   CHARACTER(1), DIMENSION(9), SAVE :: cmass
   INTEGER :: erec, i0, i1, i3, i80, i9, id, itmp, key, mcnt, srec, terec, tmpkey, tsrec
   CHARACTER(1), DIMENSION(80) :: ibuf1
   INTEGER, EXTERNAL :: strfnd
   CHARACTER(80) :: tmpbf, ucibf
   EXTERNAL cvarar, delblk, delkwd, deluci, getse, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete a mass-link

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MLNO   - mass link id number

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cend/"E", "N", "D"/
   DATA cmass/"M", "A", "S", "S", "-", "L", "I", "N", "K"/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i9 = 9
   i80 = 80

   mcnt = 0
   !     does the mass-link block exist?
   id = 11
   CALL getse(id, i1, srec, erec)
   IF (srec > 0) THEN
      !       at least one mass-link table exists
      key = srec
      tsrec = 0
      terec = 0
      Loop_1_2: DO
         !         look at records in in-memory uci for start and end of table
         CALL getuci(i0, key, ucibf)
         CALL cvarar(i80, ucibf, i80, ibuf1)
         IF (strfnd(i9, ibuf1(3), i9, cmass) > 0) THEN
            !           found beginning of a mass-link table
            mcnt = mcnt + 1
            READ(ucibf, 99001) itmp

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(12X, i8)
            !             save where this starts
            IF (itmp == Mlno) tsrec = key
         END IF
         IF (strfnd(i3, ibuf1(3), i3, cend) > 0 .AND. tsrec > 0) THEN
            !           found end of this mass-link
            IF (terec == 0) terec = key
         END IF
         !         look ahead one record for end of block
         tmpkey = key
         CALL getuci(i0, tmpkey, tmpbf)
         IF (tmpkey == erec) THEN

            IF (tsrec > 0 .AND. terec > 0) THEN
               IF (mcnt == 1) THEN
                  !           this is the only one
                  CALL delblk(id)
                  CALL delkwd(id)
               ELSE
                  Loop_2_1: DO
                     !           delete only this one
                     CALL deluci(terec)
                     IF (terec == tsrec) THEN
                        CALL deluci(terec)
                        EXIT Loop_2_1
                     END IF
                  END DO Loop_2_1
               END IF
            END IF
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2

   END IF

END SUBROUTINE delml


SUBROUTINE gtins(Init, Idno, Rorb, Ctxt, Rarea)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Init
   INTEGER, INTENT(IN) :: Idno
   INTEGER, INTENT(IN) :: Rorb
   CHARACTER(10), INTENT(OUT) :: Ctxt
   REAL, INTENT(OUT) :: Rarea
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, found, i0, i1, itmp
   INTEGER, SAVE :: erec, idkey, srec
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get an input segment into this reach or bmprac from schematic block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INIT   - flag specifying first time through (1-first)
   !     IDNO   - id number of specific operation desired
   !     RORB   - flag indicating reach(1) or bmprac(2)
   !     CTXT   - text of input segment
   !     RAREA  - area contributing to this reach or bmprac

   !     + + + LOCAL VARIABLES + + +

   !     + + + SAVES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   IF (Init == 1) THEN
      !       first time through for this item
      !       get starting and ending keys
      blkid = 10
      CALL getse(blkid, i1, srec, erec)
      idkey = srec
   END IF

   !     start here if not first time through for this item
   !     find input operations
   Ctxt = "       -99"
   found = 0
   IF (srec/=0) THEN
      !       this table exists
      CALL getuci(i0, idkey, ucibf)
      Loop_1_1: DO
         !         look for this reach or bmprac
         IF ((ucibf(44:49) == "RCHRES" .AND. Rorb == 1) .OR. (ucibf(44:49) == "BMPRAC" .AND. Rorb &
               == 2)) &
               & THEN
            !           check to see if this is the right r or b
            READ(ucibf, 99001) itmp

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(49X, i4, 27X)
            IF (itmp == Idno) THEN
               IF (ucibf(1:6) == "PERLND" .OR. ucibf(1:6) == "IMPLND") THEN
                  Ctxt = ucibf(1:10)
                  READ(ucibf, 99002) Rarea
                  found = 1
               ELSE IF (ucibf(1:6) == "RCHRES") THEN
                  Ctxt = ucibf(1:10)
                  Rarea = 1.0
                  found = 1
               ELSE IF (ucibf(1:6) == "BMPRAC") THEN
                  Ctxt = ucibf(1:10)
                  READ(ucibf, 99002) Rarea
                  found = 1
               END IF
            END IF
         END IF
         !           get next record
         IF (found == 0 .AND. idkey/=erec) CALL getuci(i0, idkey, ucibf)
         IF (idkey == erec .OR. found/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   99002 FORMAT(28X, f10.3, 42X)

END SUBROUTINE gtins


SUBROUTINE pbmpar(Cinop, Inid, Rarea, Coutop, Outid, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(6) :: Cinop
   INTEGER :: Inid
   REAL :: Rarea
   CHARACTER(6) :: Coutop
   INTEGER :: Outid
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, erec, found, i0, i1, idc, iexist, isd, itmp1, itmp2, key, len, mlno, mltype, &
         & opid, optyp, srec
   CHARACTER(1), DIMENSION(10) :: str
   CHARACTER(80) :: ucibf
   EXTERNAL decchx, defml, deluci, getml, getnxt, getse, getuci, haopsq, preuci, putuci, repuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put bmp info to uci file in memory schematic and opn seq block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CINOP  - input operation
   !     INID   - input operation id
   !     RAREA  - area factor
   !     COUTOP - output operation
   !     OUTID  - output operation id
   !     RETCOD - return code

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   Retcod = 0

   IF (Cinop == "BMPRAC" .AND. Coutop == "RCHRES") THEN
      !       see if we need to add this bmp to opn seq block
      optyp = 10
      opid = 0
      iexist = 0
      Loop_1_1: DO
         CALL getnxt(optyp, opid)
         !           this bmp already exists
         IF (opid == Inid) iexist = 1
         IF (opid <= 0) THEN

            IF (iexist/=1) THEN
               !         already in opn seq block
               !         new bmp, add to opn seq block
               CALL haopsq(Cinop, Inid, Coutop, Outid)
               Retcod = -1
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   !     get starting and ending keys for schematic block
   blkid = 10
   CALL getse(blkid, i1, srec, erec)
   key = srec

   !     find input operations
   found = 0
   IF (srec/=0) THEN
      !       this table exists
      CALL getuci(i0, key, ucibf)
      Loop_1_2: DO
         !         look for this record
         IF (ucibf(1:6) == Cinop .AND. ucibf(44:49) == Coutop) THEN
            !           check to see if these are the right ops
            READ(ucibf, 99001) itmp1

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(6X, i4, 70X)
            READ(ucibf, 99002) itmp2
            99002 FORMAT(49X, i4, 27X)
            IF (itmp1 == Inid .AND. itmp2 == Outid) THEN
               !             found the record we're looking for
               IF (Rarea > 1.0E-5) THEN
                  READ(ucibf, 99003) mlno
                  99003 FORMAT(55X, i5, 20X)
                  len = 10
                  isd = 6
                  idc = 2
                  CALL decchx(Rarea, len, isd, idc, str)
                  WRITE(ucibf, 99004) Cinop, Inid, str, Coutop, Outid, mlno
                  CALL repuci(key, ucibf)
               ELSE
                  !               the area term is zero
                  CALL deluci(key)
               END IF
               found = 1
            END IF
         END IF
         !           get next record
         IF (found == 0) CALL getuci(i0, key, ucibf)
         IF (key == erec .OR. found/=0) THEN

            IF (found == 0 .AND. Rarea > 1.0E-5) THEN
               !         this record does not exist, will need to add it
               IF (Cinop == "PERLND" .AND. Coutop == "BMPRAC") THEN
                  mltype = 1
               ELSE IF (Cinop == "IMPLND" .AND. Coutop == "BMPRAC") THEN
                  mltype = 2
               ELSE IF (Cinop == "BMPRAC" .AND. Coutop == "RCHRES") THEN
                  mltype = 3
               ELSE IF (Cinop == "PERLND" .AND. Coutop == "RCHRES") THEN
                  mltype = 8
               ELSE IF (Cinop == "IMPLND" .AND. Coutop == "RCHRES") THEN
                  mltype = 9
               ELSE IF (Cinop == "RCHRES" .AND. Coutop == "RCHRES") THEN
                  mltype = 10
               END IF
               CALL getml(mltype, mlno)
               IF (mlno < 0) THEN
                  !           default the masslink block for bmp
                  mlno = -1 * mlno
                  CALL defml(mltype, mlno)
               END IF
               len = 10
               isd = 6
               idc = 2
               CALL decchx(Rarea, len, isd, idc, str)
               WRITE(ucibf, 99004) Cinop, Inid, str, Coutop, Outid, mlno
               CALL preuci(erec)
               CALL putuci(ucibf, i1, erec)
            END IF
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   ELSE
      Retcod = 1
   END IF

   !     + + + OUTPUT FORMATS + + +
   99004 FORMAT(a6, i4, 18X, 10A1, 5X, a6, i4, 2X, i5, 20X)

END SUBROUTINE pbmpar


SUBROUTINE delbmp(Bmpid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Bmpid
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: itmnam
   INTEGER :: ival, optyp
   EXTERNAL delfil, hdelop, hgeti
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete a bmp

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     BMPID  - bmp id

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   optyp = 10
   !     get associated file unit number english
   itmnam = "BMPUNITE"
   CALL hgeti(itmnam, Bmpid, ival)
   !       delete this file from files block
   IF (ival/=0) CALL delfil(ival)
   !     get associated file unit number metric
   itmnam = "BMPUNITM"
   CALL hgeti(itmnam, Bmpid, ival)
   !       delete this file from files block
   IF (ival/=0) CALL delfil(ival)
   !     now delete the operation
   CALL hdelop(optyp, Bmpid)

END SUBROUTINE delbmp


SUBROUTINE addbmp(Messfl, Bmpid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER, INTENT(IN) :: Bmpid
   !
   ! Local variable declarations
   !
   CHARACTER(70) :: cstr
   INTEGER :: erec, i, i0, i1, idno, ifound, init, itype, key, kgrp, optyp, retcod, sno, srec, &
         & tclu, tgrp
   CHARACTER(12) :: tname
   CHARACTER(80) :: ucibf
   EXTERNAL addopb, estadd, getse, getuci, preuci, putuci, repuci, xtable
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add bmp tables

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     BMPID  - bmp id to add

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     does the bmp block exist yet?
   optyp = 10
   itype = (1000 * optyp) + 1
   CALL getse(itype, i1, srec, erec)
   IF (srec > 0) THEN
      !       this block already exists
      WRITE(99, *) "bmp block already exists"
   ELSE
      !       need to add bmp block
      idno = 100
      tname = "BMPRAC"
      srec = 0
      erec = 0
      CALL addopb(idno, tname, srec, erec)
      !       bmp block has been added
      WRITE(99, *) "bmp block had been added"
   END IF

   !     add bmp tables if necessary
   DO i = 1, 19
      !       go through each of the bmp tables
      tclu = 130
      ifound = 0
      !       check that this table exists
      idno = (optyp * 1000) + i
      CALL getse(idno, i1, srec, erec)
      IF (srec == 0) THEN
         !         this table does not exist, add it
         tgrp = 100 + i
         kgrp = i
         CALL estadd(Messfl, tclu, tgrp, kgrp, optyp, i1, srec, erec)
         key = srec
         CALL getuci(i0, key, ucibf)
         ifound = key
         WRITE(99, *) "bmp table has been added", i
      ELSE
         !         this table already exists
         WRITE(99, *) "bmp table already exists", i
         !         check to see if this record is already in table
         init = 1
         Loop_2_1: DO
            CALL xtable(Messfl, tclu, i, i1, init, i0, i1, key, ucibf, retcod)
            IF (retcod == 2) THEN
               READ(ucibf, 99001) sno

               !     + + + INPUT FORMATS + + +
               99001 FORMAT(i5, 75X)
               IF (Bmpid == sno) THEN
                  !               this record is in the table already
                  retcod = 10
                  ifound = 1
               END IF
            END IF
            init = 0
            IF (retcod == 10) THEN
               IF (ifound == 0) THEN
                  key = erec
                  CALL preuci(key)
               END IF
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      END IF

      IF (ifound == 1) THEN
         !         table already existed with this record, do nothing
         WRITE(99, *) "bmp record already existed"
      ELSE
         !         need to build this record

         WRITE(99, *) "building bmp record for bmp ", Bmpid
         IF (i == 1) THEN
            cstr = "    5    5    5    5    5    5    5" // "    5         1   12"
         ELSE IF (i == 2) THEN
            cstr = "BMP N                   1    1    3" // "         1    1"
         ELSE IF (i == 3) THEN
            cstr = "    0"
         ELSE IF (i == 4) THEN
            cstr = "      0.00"
         ELSE IF (i == 5) THEN
            cstr = "    0"
         ELSE IF (i == 6) THEN
            cstr = "                 TDS                0.00"
         ELSE IF (i == 7) THEN
            cstr = "    0"
         ELSE IF (i == 8) THEN
            cstr = "      0.00"
         ELSE IF (i == 9) THEN
            cstr = "    0    0    0"
         ELSE IF (i == 10) THEN
            cstr = "      0.00      0.00      0.00"
         ELSE IF (i == 11) THEN
            cstr = "    0    0    0    0    0    0    0    0" // "    0    0    0    0"
         ELSE IF (i == 12) THEN
            cstr = "               FECAL                0.00" // "      0.00      0.00      0.00"
         ELSE IF (i == 13) THEN
            cstr = "    0    0"
         ELSE IF (i == 14) THEN
            cstr = "      0.00      0.00"
         ELSE IF (i == 15) THEN
            cstr = "    0    0    0    0    0    0    0    0" // "    0    0"
         ELSE IF (i == 16) THEN
            cstr = "      0.00      0.00      0.00      0.00"
         ELSE IF (i == 17) THEN
            cstr = "      0.00      0.00      0.00      0.00" // "      0.00      0.00"
         ELSE IF (i == 18) THEN
            cstr = "    0    0    0    0    0"
         ELSE IF (i == 19) THEN
            cstr = "      0.00      0.00      0.00      0.00" // "      0.00"
         END IF

         WRITE(ucibf, 99002) Bmpid, cstr
         IF (ifound > 1) THEN
            CALL repuci(ifound, ucibf)
            ifound = 0
         ELSE
            CALL putuci(ucibf, i1, key)
            CALL getuci(i1, key, ucibf)
         END IF

      END IF
   END DO

   !     need to add nquals tables
   tgrp = 112
   kgrp = 12
   CALL estadd(Messfl, tclu, tgrp, kgrp, optyp, i1, srec, erec)
   key = srec
   CALL getuci(i0, key, ucibf)
   cstr = "                LEAD                0.00" // "      0.00      0.00      0.00"
   WRITE(ucibf, 99002) Bmpid, cstr
   CALL repuci(key, ucibf)

   i = -2
   CALL estadd(Messfl, tclu, tgrp, kgrp, optyp, i, srec, erec)
   key = srec
   CALL getuci(i0, key, ucibf)
   cstr = "              COPPER                0.00" // "      0.00      0.00      0.00"
   WRITE(ucibf, 99002) Bmpid, cstr
   CALL repuci(key, ucibf)

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(i5, 5X, a70)

END SUBROUTINE addbmp
