!

SUBROUTINE tsflat(wdmsfl, dsn, sfile, ihead, dafmt, beflg, ts, tu, qc, ov, tsfill, bsdate, bedate, &
      & retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: maxbuf = 20000, mxval = 30
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: wdmsfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: sfile
   INTEGER, INTENT(IN) :: ihead
   CHARACTER(64), INTENT(IN) :: dafmt
   INTEGER, INTENT(IN) :: beflg
   INTEGER, INTENT(IN) :: ts
   INTEGER, INTENT(IN) :: tu
   INTEGER, INTENT(IN) :: qc
   INTEGER, INTENT(IN) :: ov
   REAL, INTENT(IN) :: tsfill
   INTEGER, INTENT(IN), DIMENSION(6) :: bsdate
   INTEGER, INTENT(IN), DIMENSION(6) :: bedate
   INTEGER, INTENT(OUT) :: retcod
   !
   ! Local variable declarations
   !
   CHARACTER(400) :: buff
   INTEGER, DIMENSION(6) :: cdate, lsdate, tmpdat, xdate
   INTEGER :: datpos, doff, donfg, dtepos, dtspos, i, i6, lbeflg, lhead, lval, nrval, nval, totval
   CHARACTER(1), DIMENSION(6), SAVE :: datstr
   REAL, DIMENSION(maxbuf) :: dbuff
   REAL, DIMENSION(mxval) :: rval
   INTEGER, DIMENSION(mxval), SAVE :: vtype
   EXTERNAL copyi, copyr, gfmval, timadd, timbak, timdif, wdtput, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process time-series data values from flat file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number for WDM file
   !     DSN    - number of data set on which data is being stored
   !     SFILE  - source flat file containing time-series data
   !     IHEAD  - number of header lines in source file
   !     DAFMT  - format of data on source file
   !     BEFLG  - begin/end time tag flag,
   !              0 - date value indicates the start of the time interval
   !              1 - date value indicates the end of the time interval
   !     TS     - time step of the data
   !     TU     - time units of the data
   !     QC     - quality code of the data
   !     OV     - overwrite flag (1 - overwrite existing data)
   !     TSFILL - fill value for missing data values
   !     BSDATE - start date of data being stored
   !     BEDATE - end date of data being stored
   !     RETCOD - exit code

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA datstr/"Y", "M", "D", "H", "N", "S"/
   DATA vtype/mxval*2/

   !     + + + END SPECIFICATIONS + + +

   i6 = 6

   !     add data values
   dtspos = 7
   dtepos = 0
   DO i = 1, 6
      !       find start/end of date specs in format
      datpos = index(dafmt, datstr(i))
      IF (datpos > 0) THEN
         !         this date position specified in format
         !           new date start position
         IF (i < dtspos) dtspos = i
         !           new date end position
         IF (i > dtepos) dtepos = i
      END IF
   END DO
   lbeflg = beflg
   !     fill data buffer with missing value
   CALL zipr(maxbuf, tsfill, dbuff)
   !     make local copy of start date
   CALL copyi(i6, bsdate, lsdate)
   IF (lsdate(1) > 0 .AND. bedate(1) > 0) THEN
      !       start/end date specified, determine total number of values
      CALL timdif(lsdate, bedate, tu, ts, totval)
      !         only process max size of buffer at a time
      IF (totval > maxbuf) totval = maxbuf
   ELSE
      !       allow max number of values
      totval = maxbuf
   END IF

   nval = 0
   lval = 0
   donfg = 0
   lhead = ihead
   !       get next record
   !         skip any header lines
   100 READ(sfile, 99001, end=200) buff

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a400)
   lhead = lhead - 1
   GOTO 300
   !           get here on end of file
   200 donfg = 1
   300 IF (lhead >= 0) GOTO 100
   IF (donfg == 0) THEN
      !         process data value
      CALL gfmval(dafmt, buff, vtype, cdate, nrval, rval)
      IF (dtspos > 1 .AND. dtspos < 7) THEN
         !           fill current date with base date up to start position
         DO i = 1, dtspos - 1
            cdate(i) = lsdate(i)
         END DO
      END IF
      IF (dtepos > 0 .AND. dtepos < 6) THEN
         !           fill current date with base date up to start position
         DO i = dtepos + 1, 6
            !PBD             CDATE(I) = LSDATE(I)
            cdate(i) = 0
         END DO
      END IF
      IF (lsdate(1) == 0) THEN
         !           base date not yet defined, use initial date value read from file
         CALL copyi(i6, cdate, lsdate)
         IF (bedate(1) > 0) THEN
            !             end date defined also, determine total number of values
            CALL timdif(lsdate, bedate, tu, ts, totval)
            !               only process max size of buffer at a time
            IF (totval > maxbuf) totval = maxbuf
         END IF
      END IF
      IF (dtspos < 7) THEN
         !           date specified on file, use to position in data buffer
         CALL timdif(lsdate, cdate, tu, ts, doff)
         nval = doff + 1
      ELSE
         !           dates not in use, just add to next buffer position
         nval = nval + 1
      END IF
      IF (nval + nrval - 1 > totval) THEN
         !           buffer full, output to WDM now
         IF (lbeflg == 1) THEN
            !             back up a time interval for start date
            CALL copyi(i6, lsdate, tmpdat)
            DO i = 1, ts
               CALL timbak(tu, tmpdat)
            END DO
            CALL wdtput(wdmsfl, dsn, ts, tmpdat, lval, ov, qc, tu, dbuff, retcod)
         ELSE
            CALL wdtput(wdmsfl, dsn, ts, lsdate, lval, ov, qc, tu, dbuff, retcod)
         END IF
         !           re-init data buffer
         CALL zipr(lval, tsfill, dbuff)
         !           update start date
         CALL timadd(lsdate, tu, ts, lval, xdate)
         CALL copyi(i6, xdate, lsdate)
         !            NVAL = 1
         !           pbd bug fix, first time step not always at first value
         IF (dtspos < 7) THEN
            !             date specified on file, use to position in data buffer
            CALL timdif(lsdate, cdate, tu, ts, doff)
            nval = doff + 1
         ELSE
            !             dates not in use, reset buffer position
            nval = 1
         END IF
         IF (bedate(1) > 0) THEN
            !             determine total number of values
            CALL timdif(lsdate, bedate, tu, ts, totval)
            IF (totval == 0) THEN
               !               at end of time period
               donfg = 1
            ELSE IF (totval > maxbuf) THEN
               !               only process max size of buffer at a time
               totval = maxbuf
            END IF
         ELSE
            !             allow max number of values
            totval = maxbuf
         END IF
      END IF
      !         put values in buffer
      CALL copyr(nrval, rval, dbuff(nval))
      !         save current number of values
      nval = nval + nrval - 1
      lval = nval
   END IF
   IF (donfg == 1) THEN
      !         done processing values
      IF (nval <= 0) THEN
         !           no values to write
         retcod = 1
         !           put data on WDM file
      ELSE IF (lbeflg == 1) THEN
         !             back up a time interval for start date
         CALL copyi(i6, lsdate, tmpdat)
         DO i = 1, ts
            CALL timbak(tu, tmpdat)
         END DO
         CALL wdtput(wdmsfl, dsn, ts, tmpdat, nval, ov, qc, tu, dbuff, retcod)
      ELSE
         CALL wdtput(wdmsfl, dsn, ts, lsdate, nval, ov, qc, tu, dbuff, retcod)
      END IF
   END IF
   IF (donfg == 0) GOTO 100

END SUBROUTINE tsflat


SUBROUTINE gfmval(cfmt, buff, valtyp, ival, nrval, rval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(64), INTENT(IN) :: cfmt
   CHARACTER(400) :: buff
   INTEGER, INTENT(IN), DIMENSION(*) :: valtyp
   INTEGER, INTENT(OUT), DIMENSION(6) :: ival
   INTEGER, INTENT(INOUT) :: nrval
   REAL, INTENT(OUT), DIMENSION(*) :: rval
   !
   ! Local variable declarations
   !
   INTEGER :: apos, donfg, dp, dpos, flen, fpos, i, ilen, ipos, jlen, nrpt, nskip, nx, parflg, &
         & parlen, parpos, parrpt, rvpos, vpos, xpos
   CHARACTER(1) :: chfsep
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint, cknblv, lenstr, zlntxt
   CHARACTER(80) :: curfmt, lfmt, parfmt, tfmt
   CHARACTER(6), SAVE :: datstr
   CHARACTER(1), DIMENSION(400) :: lbuff
   CHARACTER(1), DIMENSION(80) :: lfmt1
   EXTERNAL cvarar, fldsep, parfnd, zljust
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Use format statement for data input to generate date
   !     and data values for the current data record.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CFMT   - character string containing format for dates/data
   !     BUFF   - current data record being processed
   !     VALTYP - array of types for values being read,
   !              1 - integer, 2 - real, 3 - character
   !     IVAL   - date for data value(s) OR name for attribute value
   !     NRVAL  - number of data values read from this record
   !     RVAL   - array of data value(s) read

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(lfmt1, lfmt)

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA datstr/"YMDHNS"/

   !     + + + END SPECIFICATIONS + + +

   nrval = 0
   donfg = 0
   rvpos = 1

   tfmt = cfmt

   CALL zljust(tfmt)
   !       strip leading left paren
   IF (tfmt(1:1) == "(") tfmt = tfmt(2:80)
   ipos = zlntxt(tfmt)
   !       strip trailing right paren
   IF (tfmt(ipos:ipos) == ")") tfmt(ipos:ipos) = " "
   curfmt = tfmt

   parflg = 0
   nskip = 1
   loop_1_1: DO
      !       parse next part of format
      IF (parflg == 0) THEN
         !         look for parentheses in format statement
         CALL parfnd(curfmt, parpos, parfmt, parrpt, parlen)
         i = index(tfmt, ",")
         IF (parpos > 0 .AND. (parpos < i .OR. i == 0)) THEN
            !           time to process parentheses, store remainder of format for later
            lfmt = curfmt(parpos + parlen:80)
            !           look for next part of format after parentheses
            ipos = index(lfmt, ",")
            IF (ipos > 0) THEN
               tfmt = lfmt(ipos + 1:80)
            ELSE
               tfmt = lfmt
            END IF
            !           make current format the contents of the parentheses
            curfmt = parfmt
            parflg = 1
         END IF
      END IF
      CALL zljust(curfmt)
      i = index(curfmt, ",")
      IF (i > 0) THEN
         !         find rightmost position of this segment
         ipos = zlntxt(curfmt(1:i - 1))
      ELSE
         !         no more commas, must be at end
         ipos = zlntxt(curfmt)
         donfg = 1
      END IF
      lfmt = curfmt(1:ipos)
      xpos = index(lfmt, "X")
      dpos = index(datstr, lfmt(1:1))
      vpos = index(lfmt, "V")
      fpos = index(lfmt, "F")
      apos = index(lfmt, "A")
      IF (xpos > 0) THEN
         !         process space skip
         IF (ipos == 1) THEN
            !           just an X, skip one space
            nx = 1
         ELSE IF (xpos == 1) THEN
            !           X at beginning, process trailing numbers
            nx = chrint(ipos - 1, lfmt1(2))
         ELSE
            !           process numbers preceeding X
            nx = chrint(ipos - 1, lfmt1(1))
         END IF
         nskip = nskip + nx
      ELSE IF (dpos > 0) THEN
         !         date specification
         IF (ipos > 1) THEN
            !           look for decimal in this element
            dp = index(lfmt(2:ipos), ".")
            IF (dp > 0) THEN
               !             period in date format, just get field width for read
               ilen = chrint(dp - 1, lfmt1(2))
            ELSE
               !             no period, width of field is all thats left
               ilen = chrint(ipos - 1, lfmt1(2))
            END IF
         ELSE
            !           no length specified, will be determined below
            ilen = 0
         END IF
         !         look for field separator to determine field width to use
         CALL fldsep(donfg, parflg, ipos, curfmt, parfmt, parrpt, tfmt, nskip, buff, flen)
         !           use length to field separator as field width
         IF (flen > 0) ilen = flen
         !           no length specified and no field separator, use rest of record
         IF (ilen <= 0) ilen = zlntxt(buff(nskip:len(buff)))
         CALL cvarar(ilen, buff(nskip:nskip + ilen - 1), ilen, lbuff)
         ival(dpos) = chrint(ilen, lbuff)
         nskip = nskip + ilen
      ELSE IF (vpos > 0) THEN
         !         data value
         IF (vpos > 1) THEN
            !           look for repeat number
            ilen = vpos - 1
            CALL cvarar(ilen, lfmt, ilen, lbuff)
            nrpt = chrint(ilen, lbuff)
            !             not a valid repeat number
            IF (nrpt == 0) nrpt = 1
         ELSE
            !           just get one value
            nrpt = 1
         END IF
         IF (ipos > vpos) THEN
            !           look for decimal in this element
            dp = index(lfmt(vpos + 1:ipos), ".")
            IF (dp > 0) THEN
               !             period in value format, just get field width for read
               ilen = chrint(dp - 1, lfmt1(vpos + 1))
            ELSE
               !             no period, width of field is all thats left
               ilen = chrint(ipos - vpos, lfmt1(vpos + 1))
            END IF
         ELSE
            !           no length specified, will be determined below
            ilen = 0
         END IF
         !         look for field separator to determine field width to use
         CALL fldsep(donfg, parflg, ipos, curfmt, parfmt, parrpt, tfmt, nskip, buff, flen)
         !           use length to field separator as field width
         IF (flen > 0) ilen = flen
         !           no length specified and no field separator, use rest of record
         IF (ilen <= 0) ilen = zlntxt(buff(nskip:len(buff)))
         DO i = 1, nrpt
            IF (zlntxt(buff(nskip:len(buff))) > 0) THEN
               !             more info on record to process
               CALL cvarar(ilen, buff(nskip:nskip + ilen - 1), ilen, lbuff)
               jlen = lenstr(ilen, lbuff)
               nrval = nrval + 1
               IF (valtyp(nrval) > 2) THEN
                  !               character, find start of string
                  dp = cknblv(jlen, lbuff)
                  dp = nskip + dp - 1
                  !               store position and length of string in buffer
                  rval(rvpos) = 100 * dp + jlen
                  !               integer or real
                  !               pbd, added to give missing value for blanks
               ELSE IF (jlen == 0) THEN
                  rval(rvpos) = -99999.00
               ELSE
                  rval(rvpos) = chrdec(jlen, lbuff)
               END IF
               rvpos = rvpos + 1
               nskip = nskip + ilen
            ELSE
               !             at end of record
               donfg = 1
               parrpt = 1
            END IF
         END DO
      ELSE IF (fpos > 0) THEN
         !         field delimeter specifier
         i = chrint(ipos - 1, lfmt1(2))
         IF (i > 0) THEN
            !           ASCII code for field separator
            chfsep = char(i)
         ELSE
            !           actual character specified
            chfsep = lfmt1(2)
         END IF
         !         move to position just after field separator
         i = index(buff(nskip:400), chfsep)
         nskip = nskip + i
      ELSE IF (apos > 0) THEN
         !         attribute name specifier, get width of field
         ilen = chrint(ipos - apos, lfmt1(apos + 1))
         CALL cvarar(ilen, buff(nskip:nskip + ilen - 1), ilen, lbuff)
         IF (ilen > 6) THEN
            !           only allow 6 characters for attribute name
            jlen = 6
         ELSE
            jlen = ilen
         END IF
         DO i = 1, jlen
            !           put up to first 6 characters into output name
            ival(i) = ichar(lbuff(i))
         END DO
         nskip = nskip + ilen
      END IF

      IF (donfg == 0) THEN
         !         move to start of next segment of format statement
         ipos = index(curfmt, ",")
         lfmt = curfmt(ipos + 1:80)
         curfmt = lfmt
         !           current format is main format, update the main
         IF (parflg == 0) tfmt = curfmt
      ELSE IF (parflg == 1) THEN
         !         parentheses in use
         IF (parrpt > 1) THEN
            !           repeating parentheses
            curfmt = parfmt
            parrpt = parrpt - 1
            donfg = 0
            !           all done with parentheses
         ELSE IF (zlntxt(tfmt) > 0) THEN
            !             more to process in original format
            curfmt = tfmt
            parflg = 0
            donfg = 0
         END IF
      END IF
      IF (donfg/=0) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE gfmval


SUBROUTINE fldsep(donfg, parflg, ipos, curfmt, parfmt, parrpt, tfmt, nskip, buff, flen)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: donfg
   INTEGER, INTENT(IN) :: parflg
   INTEGER, INTENT(IN) :: ipos
   CHARACTER(80), INTENT(IN) :: curfmt
   CHARACTER(80), INTENT(IN) :: parfmt
   INTEGER, INTENT(IN) :: parrpt
   CHARACTER(80), INTENT(IN) :: tfmt
   INTEGER, INTENT(IN) :: nskip
   CHARACTER(400), INTENT(IN) :: buff
   INTEGER, INTENT(OUT) :: flen
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: chfsep
   INTEGER, EXTERNAL :: chrint
   CHARACTER(6) :: ftmp
   INTEGER :: i, jlen
   EXTERNAL zljust
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Find length of field if a field separator follows the field.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DONFG  - flag indicating if done processing current format
   !     PARFLG - flag indicating if parentheses info being processed
   !     IPOS   - position in current format
   !     CURFMT - current format being processed
   !     PARFMT - parenthese format
   !     PARRPT - repeat indicator for parentheses processing
   !     TFMT   - main format
   !     NSKIP  - position on record being read
   !     BUFF   - text buffer containing record being read
   !     FLEN   - field length if field separator found (otherwise 0)

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   flen = 0

   IF (donfg == 0 .OR. parflg == 1) THEN
      !       more in format, see if next element is field separator
      IF (donfg == 0) THEN
         !         more in current format, look at next element
         ftmp = curfmt(ipos + 2:ipos + 7)
      ELSE IF (parrpt > 1) THEN
         !         done with paren, but still repeating, look at 1st element
         ftmp = parfmt(1:6)
      ELSE
         !         done with paren and repeats, look at next element in main format
         ftmp = tfmt(2:7)
      END IF
      CALL zljust(ftmp)
      IF (ftmp(1:1) == ",") THEN
         !         remove comma
         ftmp(1:1) = " "
         CALL zljust(ftmp)
      END IF
      IF (ftmp(1:1) == "F") THEN
         !         next element of format is field separator, remove F character
         ftmp = ftmp(2:6)
         jlen = index(ftmp, ",")
         !           no commas, look for blank
         IF (jlen == 0) jlen = index(ftmp, " ")
         IF (jlen > 1) THEN
            !           something follows F character
            jlen = jlen - 1
            i = chrint(jlen, ftmp(1:jlen))
            IF (i > 0) THEN
               !             ASCII code for field separator
               chfsep = char(i)
            ELSE
               !             actual character specified
               chfsep = ftmp(1:1)
            END IF
            flen = index(buff(nskip:400), chfsep) - 1
         END IF
      END IF
   END IF

END SUBROUTINE fldsep


SUBROUTINE parfnd(tfmt, parpos, parfmt, parrpt, parlen)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(80) :: tfmt
   INTEGER, INTENT(INOUT) :: parpos
   CHARACTER(80), INTENT(OUT) :: parfmt
   INTEGER, INTENT(INOUT) :: parrpt
   INTEGER, INTENT(OUT) :: parlen
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: chrint, zlntxt
   INTEGER :: ilen, ipos
   CHARACTER(1), DIMENSION(10) :: lbuff
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Find any embedded parentheses in the format statement.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     TFMT   - text containing current format statement
   !     PARPOS - position in format of the start of the parentheses
   !     PARFMT - text within the parentheses in the format
   !     PARRPT - number of times to repeat format info within the parentheses
   !     PARLEN - number of characters from start to end of parentheses

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   parfmt = " "
   parrpt = 0
   parpos = index(tfmt, "(")
   IF (parpos > 0) THEN
      !       parenthesis embedded in format
      IF (parpos > 1) THEN
         !         look for repeat indicator
         ipos = parpos
         loop_1_1: DO
            ipos = ipos - 1
            IF (tfmt(ipos:ipos) == "," .OR. ipos <= 1) THEN
               !           move up to position after comma
               IF (ipos > 1) ipos = ipos + 1
               ilen = parpos - ipos
               IF (ilen > 0) THEN
                  !           read preceeding characters
                  CALL cvarar(ilen, tfmt(ipos:parpos), ilen, lbuff)
                  parrpt = chrint(ilen, lbuff)
               END IF
               EXIT loop_1_1
            END IF
         END DO loop_1_1
      END IF
      !         assume indefinite repeating
      IF (parrpt == 0) parrpt = 1000
      ipos = index(tfmt, ")")
      IF (ipos > 0) THEN
         !         right paren found, store contents between parentheses
         parfmt = tfmt(parpos + 1:ipos - 1)
      ELSE
         !         did not find right paren, use remainder of format
         ipos = zlntxt(tfmt)
         parfmt = tfmt(parpos + 1:ipos)
      END IF
      parlen = ipos - parpos + 1
   END IF

END SUBROUTINE parfnd
