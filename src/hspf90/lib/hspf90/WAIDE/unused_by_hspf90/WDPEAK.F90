!

SUBROUTINE gettb(Messfl, Tname, Wdmsfl, Dsn, Mrec, J407fg, Initfg, Nrow, Pk, Wyr, Qflg, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mrec
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(16), INTENT(IN) :: Tname
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: J407fg
   INTEGER, INTENT(IN) :: Initfg
   INTEGER, INTENT(OUT) :: Nrow
   REAL, INTENT(OUT), DIMENSION(Mrec) :: Pk
   INTEGER, INTENT(OUT), DIMENSION(Mrec) :: Wyr
   CHARACTER(1), INTENT(OUT), DIMENSION(12, Mrec) :: Qflg
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(12) :: acol, alen, anum, xcol, xlen
   INTEGER :: aflds, agrp, aqnu, aspa, chgfg, datflg, ecol, errcod, etemp, frow, fspa, grp, i, i1, &
         & i80, j, k, lclu, lgrp, lmesfl, maxyr, minyr, mxtbtl, qnu, saind, salen, stemp, &
         & tabid, xflds, xspa
   CHARACTER(1), DIMENSION(12) :: atyp, xtyp
   CHARACTER(80) :: buf
   CHARACTER(5) :: fmti
   CHARACTER(7) :: fmtr
   INTEGER, DIMENSION(200) :: imo
   CHARACTER(16) :: mname
   CHARACTER(1), DIMENSION(80, 200) :: tbcbuf
   REAL, DIMENSION(4000) :: tbrbuf
   INTEGER, DIMENSION(4) :: xnum
   EXTERNAL chrchr, wdbsgi, wdtbcg, wdtbsp, wtbdcd, wtbget
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     GETTB retrieves annual peak data from ANNUAL PEAKS tables
   !     on the WDM file for use in J407.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     TNAME  - table name of data on WDM
   !     WDMSFL - WDM data file number
   !     DSN    - data set number
   !     MREC   - maximum number of peaks allowed
   !     J407FG - 0 = use full period of record
   !              1 = limit output based on start and end attributes
   !                  J407BY and J407EY
   !     INITFG - initialize screen flag
   !              0 - dont init, add to existing text on screen
   !              1 - first write to screen, init screen
   !     NROW   - number of rows in table
   !     PK     - annual peak discharge
   !     WYR    - water year
   !     QFLG   - peak discharge quality code
   !     RETCOD - return code from wdm retrieval, standard codes
   !              except -321 means table templete names didn't match

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i80 = 80
   mxtbtl = 20 * Nrow
   tabid = 1
   frow = 1
   fspa = 1

   !     get actual location of table data set template
   grp = 20
   qnu = 1
   CALL wdtbcg(Messfl, Wdmsfl, grp, qnu, lmesfl, lclu, lgrp, Retcod)
   IF (Retcod == 0) THEN
      !       get info on table format
      CALL wdtbsp(lmesfl, lclu, lgrp, mname, xflds, xtyp, xlen, xcol, xspa, xnum, agrp, aqnu, &
            & aflds, atyp, alen, acol, aspa, anum, Retcod)
      IF (mname == Tname) THEN
         datflg = 1
         !         get the table data
         CALL wtbget(Wdmsfl, Dsn, Tname, tabid, datflg, frow, Nrow, fspa, xspa, tbrbuf, Retcod)
         IF (Retcod == 0) THEN
            CALL wtbdcd(xflds, Nrow, xspa, xlen, xtyp, xcol, tbrbuf, mxtbtl, tbcbuf, Retcod)
            IF (Retcod == 0) THEN
               !             decode and load data arrays
               fmti = "(I  )"
               DO i = 1, Nrow
                  WRITE(fmti(3:4), "(I2)") xlen(1)
                  ecol = xcol(1) + xlen(1) - 1
                  CALL chrchr(i80, tbcbuf(1, i), buf)
                  READ(buf(xcol(1):ecol), fmti, ERR=5) Wyr(i)
                  WRITE(fmti(3:4), "(I2)") xlen(2)
                  ecol = xcol(2) + xlen(2) - 1
                  READ(buf(xcol(2):ecol), fmti, ERR=5) imo(i)
               END DO
               !             adjust year to water year
               5 minyr = 9999
               maxyr = -9999
               DO i = 1, Nrow
                  IF (imo(i) > 9) Wyr(i) = Wyr(i) + 1
                  IF (Wyr(i) < minyr) minyr = Wyr(i)
                  IF (Wyr(i) > maxyr) maxyr = Wyr(i)
               END DO
               fmtr = "(F  .0)"
               WRITE(fmtr(3:4), "(I2)") xlen(4)
               ecol = xcol(4) + xlen(4) - 1
               DO i = 1, Nrow
                  CALL chrchr(i80, tbcbuf(1, i), buf)
                  READ(buf(xcol(4):ecol), fmtr, ERR=10) Pk(i)
                  CALL chrchr(xlen(5), tbcbuf(xcol(5), i), Qflg(1, i))
               END DO

               10 IF (J407fg == 1) THEN
                  !               get begining and ending year as attributes and check
                  chgfg = 0
                  saind = 278
                  salen = 1
                  CALL wdbsgi(Wdmsfl, Dsn, saind, salen, stemp, errcod)
                  IF (errcod == 0 .AND. stemp > minyr .AND. stemp < maxyr) THEN
                     minyr = stemp
                     chgfg = 1
                  END IF
                  saind = 279
                  CALL wdbsgi(Wdmsfl, Dsn, saind, salen, etemp, errcod)
                  IF (errcod == 0 .AND. etemp > minyr .AND. etemp < maxyr) THEN
                     maxyr = etemp
                     chgfg = 1
                  END IF
                  IF (chgfg == 1) THEN
                     j = 0
                     DO i = 1, Nrow
                        IF (Wyr(i) >= minyr .AND. Wyr(i) <= maxyr) THEN
                           j = j + 1
                           Wyr(j) = Wyr(i)
                           Pk(j) = Pk(i)
                           DO k = 1, 12
                              Qflg(k, j) = Qflg(k, i)
                           END DO
                        END IF
                     END DO
                     !                 reset number of rows(years)
                     Nrow = j
                  END IF
               END IF
            END IF
         END IF
      ELSE
         !         set retcod if not 0
         IF (Retcod == 0) Retcod = -321
      END IF
   END IF

END SUBROUTINE gettb


SUBROUTINE getts(Wdmsfl, Dsn, Mrec, Pk, Wyr, Qflg, Nrec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mrec
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   REAL, INTENT(OUT), DIMENSION(Mrec) :: Pk
   INTEGER, INTENT(OUT), DIMENSION(Mrec) :: Wyr
   CHARACTER(1), INTENT(OUT), DIMENSION(12, Mrec) :: Qflg
   INTEGER, INTENT(OUT) :: Nrec
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blk
   INTEGER :: delt, dtran, errcod, etemp, flg, gpflg, j, jyr, nval, retcod, saind, salen, stemp, &
         & tdsfrc, tunits
   INTEGER, DIMENSION(6) :: eyr, syr
   INTEGER, SAVE :: l12
   REAL, DIMENSION(200) :: val
   EXTERNAL wdbsgi, wdtget, wtfndt, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Retrieves time series data from a WDM file for use in J407.
   !     Does NOT retrieve any quality flags!!!  Returns blank
   !     strings for quality flag.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTION + + +
   !     WDMSFL - Fortran unit number of WDM file
   !     DSN    - data set number
   !     MREC   - maximum number of peaks to retrieve
   !     PK     - annual maximum peak discharge
   !     WYR    - water year of peak
   !     QFLG   - data quality flags for peak
   !     NREC   - number of annual peaks
   !     MREC   - maximum number of peaks

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INTIALIZATIONS + + +
   DATA blk, l12/" ", 12/

   !     + + + END SPECIFICATIONS + + +

   !     get start and end dates then peaks and quality flags
   gpflg = 1
   tdsfrc = 1
   CALL wtfndt(Wdmsfl, Dsn, gpflg, tdsfrc, syr, eyr, retcod)
   !     get begining and ending year as attributes and check
   saind = 278
   salen = 1
   CALL wdbsgi(Wdmsfl, Dsn, saind, salen, stemp, errcod)
   IF (errcod == 0 .AND. stemp > syr(1) .AND. stemp < eyr(1)) syr(1) = stemp
   saind = 279
   CALL wdbsgi(Wdmsfl, Dsn, saind, salen, etemp, errcod)
   IF (errcod == 0 .AND. etemp > syr(1) .AND. etemp < eyr(1)) eyr(1) = etemp

   IF (retcod == 0) THEN
      tunits = 6
      dtran = 0
      delt = 1
      nval = eyr(1) - syr(1) + 1
      flg = 31
      CALL wdtget(Wdmsfl, Dsn, delt, syr, nval, dtran, flg, tunits, val, retcod)

      IF (retcod == 0) THEN
         !         fill water year, peak, and quality arrays
         jyr = 0
         l12 = 12
         DO j = 1, nval
            IF (val(j) >= 0.0) THEN
               jyr = jyr + 1
               Pk(jyr) = val(j)
               Wyr(jyr) = syr(1) + j - 1
               CALL zipc(l12, blk, Qflg(1, jyr))
            END IF
         END DO
         Nrec = jyr
      ELSE
         !         couldn't get data
         Nrec = -1
      END IF
   ELSE
      Nrec = -1

   END IF

END SUBROUTINE getts


SUBROUTINE wdpkgt(Messfl, Wdmsfl, Dsn, Maxpks, Numpks, Pk, Wyr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxpks
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT) :: Numpks
   REAL, INTENT(OUT), DIMENSION(Maxpks) :: Pk
   INTEGER, INTENT(OUT), DIMENSION(Maxpks) :: Wyr
   !
   ! Local variable declarations
   !
   INTEGER :: init, j407fg, lrec, retcod, tabid, tbcnt, tgrp, tgrpt, tqnu
   CHARACTER(1), DIMENSION(2) :: mfid
   CHARACTER(1), DIMENSION(12, 200) :: qcod
   CHARACTER(16) :: tname
   EXTERNAL gettb, getts, wdtbfx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine retrieves annual time series from a WDM data set
   !     for either a table or time series type data set.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - AIDE messgae file with table templet
   !     WDMSFL - users WDM file containing the data set
   !     DSN    - data set number for the annual time series
   !     MAXPKS - size of PK and WY arrays
   !     NUMPKS - number of peaks(years) retrieved
   !     PK     - annual series
   !     WYR    - water year associated with each annual series value

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     check for data set type
   tname = "AN.PEAKS        "
   tabid = 1
   CALL wdtbfx(Wdmsfl, Dsn, tabid, tname, tbcnt, lrec, tgrpt, mfid, tgrp, tqnu, Numpks, retcod)
   IF (retcod == 0) THEN
      !       must be table dataset
      j407fg = 0
      init = 1
      CALL gettb(Messfl, tname, Wdmsfl, Dsn, Maxpks, j407fg, init, Numpks, Pk, Wyr, qcod, retcod)
   ELSE
      !       must be time series data set
      CALL getts(Wdmsfl, Dsn, Maxpks, Pk(1), Wyr(1), qcod(1, 1), Numpks)
   END IF

END SUBROUTINE wdpkgt
