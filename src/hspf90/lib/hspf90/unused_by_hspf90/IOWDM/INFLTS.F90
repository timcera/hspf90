!

SUBROUTINE inflts(messfl, wdmfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: wdmfl
   !
   ! Local variable declarations
   !
   INTEGER :: beflg, cdsn, cnum, dscfrm, dsstat, dstype, i, i0, i1, i4, i6, i64, ihead, inum, &
         & iret, ov, qc, resp, retcod, sclu, sfile, sgrp, vers
   INTEGER, DIMENSION(6) :: cval, edate, sdate
   CHARACTER(64) :: dafmt
   CHARACTER(64), DIMENSION(1) :: fname
   INTEGER, DIMENSION(1) :: iar
   INTEGER, DIMENSION(15) :: ival
   CHARACTER(8), DIMENSION(1) :: pthnam
   INTEGER, DIMENSION(5), SAVE :: space
   CHARACTER(1), DIMENSION(64) :: tbuff
   INTEGER, DIMENSION(7), SAVE :: time
   EXTERNAL carvar, copyi, cvarar, distop, getfun, indsgt, indslc, indssp, infree, initat, pmxtxi, &
         & prntxt, q1edit, q1init, qfclos, qgetco, qgetf, qgeti, qgetop, qgetr, qgtctf, qresp, &
         & qsetco, qsetfn, qseti, qsetop, qsetr, qstctf, qupcas, tsflat, zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Input time-series data from a flat file to WDM.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     WDMFL  - Fortran unit number for WDM file

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA space, time/35, 70, 150, 1, 1, 4, 6, 1, 1, 1, 1900, 1/

   !     + + + END SPECIFICATIONS + + +

   sclu = 125

   i0 = 0
   i1 = 1
   i4 = 4
   i6 = 6
   i64 = 64

   fname(1) = " "
   sfile = 0
   ihead = 0
   ov = 0
   qc = 0
   beflg = 0
   dafmt = " "
   cdsn = 0
   CALL zipi(i6, i0, sdate)
   CALL zipi(i6, i0, edate)
   dsstat = 1
   dscfrm = 3

   !     initialize attribute arrays
   vers = 4
   CALL initat(vers, space, time)
   loop_1_1: DO

      !       select a time-series input option
      sgrp = 1
      CALL qresp(messfl, sclu, sgrp, resp)

      CALL zstcma(i4, i1)
      IF (resp == 1) THEN
         !         specify source flat file
         sgrp = 10
         CALL q1init(messfl, sclu, sgrp)
         IF (sfile > 0) THEN
            !           file already open, save file name
            INQUIRE(sfile, name=fname(1))
            !           put opened file name in field as default
            CALL qsetfn(i1, fname)
            !           close file for now
            CALL qfclos(sfile, i0)
         END IF
         !         header lines
         ival(1) = ihead
         CALL qseti(i1, ival)
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !           get file name and number of header lines
            CALL qgetf(i1, ival)
            sfile = ival(1)
            !           header stuff
            CALL qgeti(i1, ival)
            ihead = ival(1)
         ELSE IF (fname(1)/=" ") THEN
            !           previous command selected, reopen old file
            CALL getfun(i1, sfile)
            OPEN(sfile, file=fname(1))
         END IF
      ELSE IF (resp == 2) THEN
         !         specify format
         IF (sfile > 0) THEN
            !           source file open, get options
            sgrp = 20
            CALL q1init(messfl, sclu, sgrp)
            !           set format
            CALL cvarar(i64, dafmt, i64, tbuff)
            CALL qstctf(i1, i64, tbuff)
            !           display top of file
            i = 10
            CALL distop(sfile, ihead, i)
            !           edit options
            CALL q1edit(iret)
            IF (iret == 1) THEN
               !             continue, get format
               CALL qgtctf(i1, i64, tbuff)
               !             convert format to upper case
               CALL qupcas(i64, tbuff)
               CALL carvar(i64, tbuff, i64, dafmt)
            END IF
         ELSE
            !           source file not open yet
            sgrp = 21
            CALL prntxt(messfl, sclu, sgrp)
         END IF
      ELSE IF (resp == 3) THEN
         !         define target data set
         sgrp = 30
         CALL q1init(messfl, sclu, sgrp)
         !         determine firts free data set
         CALL infree(wdmfl, i1, i1, i1, ival(1), retcod)
         !         set data-set number
         CALL qseti(i1, ival)
         !         set data-set option to default of NEW
         iar(1) = 1
         CALL qsetop(i1, i1, iar, iar, iar)
         !         overwrite flag
         cval(1) = ov + 1
         CALL qsetco(i1, cval)
         !         edit options
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !           continue, get dsn
            CALL qgeti(i1, ival)
            cdsn = ival(1)
            !           get data-set option
            CALL qgetop(i1, iar)
            dsstat = iar(1)
            !           overwrite flag
            CALL qgetco(i1, cval)
            ov = cval(1) - 1
         END IF
      ELSE IF (resp == 4) THEN
         !         location and description parameters
         pthnam(1) = "T       "
         CALL indslc(messfl, i1, pthnam, iret)
      ELSE IF (resp == 5) THEN
         !         time parameters
         sgrp = 50
         CALL q1init(messfl, sclu, sgrp)
         !         tsbyr, tsstep, quality code, dates
         ival(1) = aival(6)
         ival(2) = aival(7)
         ival(3) = qc
         CALL copyi(i6, sdate, ival(4))
         CALL copyi(i6, edate, ival(10))
         inum = 15
         CALL qseti(inum, ival)
         !         tcode, tgroup (adjusted), tsform, compfg, vbtime
         aival(2) = aival(2) - 2
         i = 5
         CALL copyi(i, aival, cval)
         cval(6) = beflg + 1
         cnum = 6
         CALL qsetco(cnum, cval)
         !         tsfill
         CALL qsetr(i1, arval(1))
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !           continue, get integer values
            CALL qgeti(inum, ival)
            aival(6) = ival(1)
            aival(7) = ival(2)
            qc = ival(3)
            CALL copyi(i6, ival(4), sdate)
            CALL copyi(i6, ival(10), edate)
            !           get character values
            CALL qgetco(cnum, cval)
            i = 5
            CALL copyi(i, cval, aival)
            aival(2) = aival(2) + 2
            beflg = cval(6) - 1
            !           get real
            CALL qgetr(i1, arval)
         END IF
      ELSE IF (resp == 6) THEN
         !         space parameters
         !         fake a table data set to get only space parms (no time parms)
         dstype = 2
         pthnam(1) = "T       "
         CALL indssp(messfl, i1, pthnam, dstype, iret)
      ELSE IF (resp == 7) THEN
         !         process input flat file
         IF (sfile > 0 .AND. dafmt/=" ") THEN
            !           source file open, activate data set
            i = 99
            dstype = 1
            pthnam(1) = "IT      "
            CALL indsgt(messfl, wdmfl, i, i1, pthnam, dsstat, dscfrm, dstype, i1, cdsn, retcod)
            IF (retcod == 1) THEN
               !             process flat file
               sgrp = 70
               ival(1) = cdsn
               CALL pmxtxi(messfl, sclu, sgrp, i1, i1, i1, i1, ival)
               CALL tsflat(wdmfl, cdsn, sfile, ihead, dafmt, beflg, aival(7), aival(1), qc, ov, &
                     & arval(1), sdate, edate, iret)
               REWIND sfile
            ELSE
               !             problem activating data set
               sgrp = 73
               CALL prntxt(messfl, sclu, sgrp)
            END IF
         ELSE IF (sfile == 0) THEN
            !           source file not open yet
            sgrp = 71
            CALL prntxt(messfl, sclu, sgrp)
         ELSE
            !           no format entered yet
            sgrp = 72
            CALL prntxt(messfl, sclu, sgrp)
         END IF
      END IF
      CALL zstcma(i4, i0)
      IF (resp == 8) THEN

         !       close source file
         IF (sfile > 0) CALL qfclos(sfile, i0)
         EXIT loop_1_1
      END IF
   END DO loop_1_1

END SUBROUTINE inflts


SUBROUTINE distop(sfile, ih, maxlin)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: sfile
   INTEGER, INTENT(IN) :: ih
   INTEGER, INTENT(IN) :: maxlin
   !
   ! Local variable declarations
   !
   INTEGER :: i, i0, i155, i78, ilen, im1, j, nh, nlines
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(1), DIMENSION(156) :: tbuff
   EXTERNAL zbldwr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Display top of source flat file on screen to assist
   !     in Format specification.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SFILE  - Fortran unit number for source flat file
   !     IH     - number of header lines in source file
   !     MAXLIN - max number of lines to display

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   im1 = -1
   i78 = 78
   i155 = 155

   IF (ih > 3) THEN
      !       only display last 3 header lines
      nh = ih
      loop_1_1: DO
         !         read and ignore lines before last 3
         READ(sfile, 99001, err=100, end=100) tbuff
         nh = nh - 1
         IF (nh <= 3) EXIT loop_1_1
      END DO loop_1_1
   END IF

   nlines = 0
   DO i = 1, 5
      !       display up to 5 records
      IF (nlines < maxlin) THEN
         !         read record and display it
         READ(sfile, 99001, err=100, end=100) tbuff
         ilen = lenstr(i155, tbuff)
         IF (ilen > 78) THEN
            !           need two lines for this record
            CALL zbldwr(i78, tbuff, i0, im1, j)
            nlines = nlines + 1
            IF (nlines < maxlin) THEN
               !             put symbol in text to indicate word wrapping
               tbuff(78) = ">"
               ilen = ilen - 77
               CALL zbldwr(ilen, tbuff(78), i0, im1, j)
            END IF
         ELSE
            !           record will fit on this line
            CALL zbldwr(ilen, tbuff, i0, im1, j)
         END IF
         nlines = nlines + 1
      END IF
   END DO

   !       get here on read error or end of file
   !       (sorry about the hard exits from the above loops,
   !        but at least they only go to one place)

   !     reset to start of source file
   100 REWIND sfile

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(156A1)

END SUBROUTINE distop
