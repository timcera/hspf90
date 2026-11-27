!

SUBROUTINE prwmti(Wdmsfl, Sucifl, Dsn, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  import WDM timeseries data from sequential file to WDMSFL

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sucifl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  SUCIFL - Fortran unit number of sequential file
   !  DSN    - data set number to write timser data on
   !  RETCOD - return code from data import operation

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(6) :: curdat, tmpdat
   INTEGER(KIND=INT32) :: curnov, j, j1, j2, nownov, numwmx, tmpnov
   INTEGER :: curqua, curtst, curtun, donblk, donfg, dtovwr, i, tmpcmp, tmpqua, tmptst, tmptun
   REAL, DIMENSION(6) :: tmprvl
   REAL, DIMENSION(6000) :: yx

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL prwmtx, timadd, wdatcp, wdtput

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   curnov = 0
   tmpnov = 0
   dtovwr = 0
   donfg = 0
   numwmx = 6000

   100 IF (tmpnov == 0) THEN
      !     read a bcw from sequential file
      READ(Sucifl, 99001, ERR=150, END=150) tmpdat, tmptun, tmptst, tmpqua, tmpnov, tmpcmp, &
            & (tmprvl(i), i = 1, 2)

      !     + + + INPUT FORMATS + + +
      !1000 FORMAT (4X,I4,5I3,3X,3I3,I6,I3,7X,2(1X,G11.4))
      !1010 FORMAT (3X,6(1X,G11.4))
      !     format modified 6/29/98, kmf
      99001 FORMAT(4X, i4, 5I3, 3X, 3I3, i6, i3, 7X, 2(g12.4))
      GOTO 200
      !     read error, end of data
      150 donfg = 1
   ELSE
      !     update temp date to new start of buffer
      CALL timadd(curdat, tmptun, tmptst, nownov, tmpdat)
   END IF

   200 IF (curnov > 0 .AND. (curnov + tmpnov > numwmx .OR. donfg == 1 .OR. tmptun/=curtun .OR. &
         & tmpqua/=curqua .OR. tmptst/=curtst)) THEN
      !     NOT (never will get here - write forced below, makes for shorter blocks)
      CALL wdtput(Wdmsfl, Dsn, curtst, curdat, curnov, dtovwr, curqua, curtun, yx, Retcod)
      CALL prwmtx(Dsn, curtst, curnov, curtun, curqua, curdat, Retcod)
      curnov = 0
   END IF

   IF (donfg == 0) THEN
      IF (curnov == 0) THEN
         !        first time in buffer, fill constants
         CALL wdatcp(tmpdat, curdat)
         curtun = tmptun
         curtst = tmptst
         curqua = tmpqua
      END IF
      !     add data to buffer
      nownov = tmpnov
      IF (tmpnov > numwmx) nownov = numwmx
      tmpnov = tmpnov - nownov
      IF (tmpcmp == 0) THEN
         !        uncompressed data
         j1 = 1
         j2 = 2
         donblk = 0
         Loop_1_1: DO
            IF (j2 >= nownov) THEN
               !              we have read all values
               j2 = nownov
               donblk = 1
            END IF
            DO j = j1, j2
               yx(j + curnov) = tmprvl(j - j1 + 1)
            END DO
            IF (j2 < nownov) THEN
               !              read more values
               READ(Sucifl, 99002) tmprvl
               99002 FORMAT(3X, 6(g12.4))
               j1 = j2 + 1
               j2 = j1 + 5
            END IF
            IF (donblk/=0) EXIT Loop_1_1
         END DO Loop_1_1
      ELSE
         !        compressed data
         DO j = 1, nownov
            yx(j + curnov) = tmprvl(1)
         END DO
      END IF
      !     update number of values
      curnov = curnov + nownov
      !     IF (CURNOV.GT.0) THEN
      !     force a write here
      !     CALL WDTPUT (WDMSFL,DSN,CURTST,CURDAT,CURNOV,
      !     I                  DTOVWR,CURQUA,CURTUN,YX,
      !     O                   RETCOD)
      !     CALL PRWMTX (DSN,CURTST,CURNOV,CURTUN,CURQUA,CURDAT,
      !     M                 RETCOD)
      !     CURNOV= 0
      !     END IF
   END IF

   IF (donfg == 0) GOTO 100

END SUBROUTINE prwmti


SUBROUTINE prwmtx(Dsn, Curtst, Curnov, Curtun, Curqua, Curdat, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determine if there is a problem with a retcod

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Curtst
   INTEGER, INTENT(IN) :: Curnov
   INTEGER, INTENT(IN) :: Curtun
   INTEGER, INTENT(IN) :: Curqua
   INTEGER, INTENT(IN), DIMENSION(6) :: Curdat
   INTEGER, INTENT(INOUT) :: Retcod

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

   IF (Retcod/=0) THEN
      !     error on write to wdmsfl, see how bad
      IF (Curqua == 31 .AND. Retcod == -15) THEN
         !        ok for for missing
         Retcod = 0
      ELSE
         !        might be a problem, print retcod for user to investigate
         WRITE(99, 99001) Retcod, Dsn, Curtst, Curtun, Curnov, Curqua, Curdat

         !        + + + ARGUMENT DEFINITIONS + + +
         !        DSN    - data set number to write timser data on
         !        CURTST - current timestep
         !        CURNOV - current number of values
         !        CURTUN - current time units
         !        CURQUA - current quality code
         !        CURDAT - current date
         !        RETCOD - return code from timeseries data put

         !        + + + OUTPUT FORMATS + + +
         99001 FORMAT(" *** WARNING on timeseries ADD, return code:", i4, /, &
               &"     You should verify that data was correctly added.", /, "     DSN:", i6, &
               &"  TST,TUN,NOV,QUA", 4I5, /, "     DATE:", i5, 5I3)
      END IF
      !JK   DONFG= 1
   END IF

END SUBROUTINE prwmtx


SUBROUTINE prwmdi(Wdmsfl, Sucifl, Dsn, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  import DLG type datasets

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sucifl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for sequential import file
   !  DSN    - dataset number on WDM file
   !  RETCOD - return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(3), SAVE :: cend
   CHARACTER(1), DIMENSION(5), SAVE :: cgroup
   CHARACTER(1), DIMENSION(15), SAVE :: ctype
   INTEGER, SAVE :: i12, i3, i4, i5

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: att1, att2, donfg, i, id, ilen, ipos, itmp, itype, j, j1, j2, npts
   REAL, DIMENSION(2400) :: dlgbuf
   CHARACTER(4) :: grname
   CHARACTER(1), DIMENSION(80) :: ibuff

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ctype, cgroup, cend/"L", "I", "N", "E", " ", "A", "R", "E", "A", " ", "N", "O", "D", "E", &
         &" ", "G", "R", "O", "U", "P", "E", "N", "D"/
   DATA i3, i4, i5, i12/3, 4, 5, 12/

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, wdlput

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  read first group's header info
   READ(Sucifl, 99001) ibuff
   IF (strfnd(i5, ibuff, i5, cgroup) > 0) THEN
      !     group found, begin import of it
      !     start of new group, determine type of data
      50 i = 15
      itype = strfnd(i, ctype, i5, ibuff(13))
      IF (itype > 0) itype = (itype - 1) / 5 + 1
      att1 = chrint(i5, ibuff(29))
      att2 = chrint(i5, ibuff(45))
      donfg = 0
      Loop_1_2: DO
         !        read subgroup's id and length
         READ(Sucifl, 99001) ibuff
         IF (strfnd(i5, ibuff, i5, cgroup)/=0 .OR. strfnd(i5, ibuff, i3, cend)/=0) THEN
            !           new group starting or end of data for dsn
            donfg = 1
         ELSE
            !           import this subgroup, determine id and length
            id = chrint(i3, ibuff)
            ilen = chrint(i5, ibuff(4))
            IF (id == 1) THEN
               !              determine internal number and coordinates (if any)
               i = i5 + 1
               itmp = chrint(i, ibuff(9))
               dlgbuf(1) = itmp
               IF (ilen > 1) THEN
                  !                 get coordinates
                  dlgbuf(2) = chrdec(i12, ibuff(15))
                  dlgbuf(3) = chrdec(i12, ibuff(27))
               END IF
               IF (ilen > 3) THEN
                  !                 read name from file
                  READ(Sucifl, 99001) ibuff
                  !                 put name into buffer
                  DO i = 1, ilen - 3
                     ipos = 4 * (i - 1) + 1
                     CALL carvar(i4, ibuff(ipos), i4, grname)
                     READ(grname, 99002) dlgbuf(i + 3)
                     99002 FORMAT(a4)
                  END DO
               END IF
               !              put info on WDM file
               CALL wdlput(Wdmsfl, Dsn, itype, att1, att2, id, ilen, dlgbuf, Retcod)
            ELSE IF (id == 2) THEN
               !              read coordinates of each point
               npts = ilen / 2
               j1 = 1
               j2 = 3
               Loop_2_1: DO
                  IF (j2 > npts) j2 = npts
                  READ(Sucifl, 99003)(dlgbuf(j), dlgbuf(j + npts), j = j1, j2)
                  99003 FORMAT(3(2F12.2))
                  j1 = j1 + 3
                  j2 = j2 + 3
                  IF (j1 > npts) THEN
                     !                    put info on WDM file
                     CALL wdlput(Wdmsfl, Dsn, itype, att1, att2, id, ilen, dlgbuf, Retcod)
                     EXIT Loop_2_1
                  END IF
               END DO Loop_2_1
            END IF
         END IF
         IF (donfg/=0) THEN
            IF (strfnd(i5, ibuff, i5, cgroup) <= 0) EXIT Loop_1_2
            GOTO 50
         END IF
      END DO Loop_1_2
   END IF

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(80A1)

END SUBROUTINE prwmdi


SUBROUTINE prwmai(Wdmsfl, Sucifl, Dsn, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  import attribute type question from sequential message file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sucifl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  SUCIFL - Fortran unit number for sequential message file
   !  DSN    - dataset number on WDM file
   !  RETCOD - return code -  0 - no problem,
   !  -151 - errors found and reported on unit 99

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(5), SAVE :: cattr, chind
   INTEGER, SAVE :: i40, i5

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: atcnt, atind, cont, dsinit, i, ierr, itmp, latind
   CHARACTER(6) :: atnam
   CHARACTER(1), DIMENSION(40) :: ibuf1
   CHARACTER(40) :: ibuff, xbuff
   CHARACTER(78) :: tbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ibuf1, ibuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrint, lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i5, i40/5, 40/
   DATA cattr, chind/"#", "A", "T", "T", "R", "I", "N", "D", "E", "X"/

   !  + + + EXTERNALS + + +
   EXTERNAL pratim, wadnsa, zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0

   cont = 1
   atcnt = 0
   dsinit = 1
   Loop_1_1: DO

      !     find first question, read until #ATTRIBUTE
      READ(Sucifl, 99001) ibuff
      IF (strfnd(i5, ibuf1, i5, cattr)/=0) EXIT Loop_1_1
   END DO Loop_1_1

   !  import until END DATA
   100 ierr = 0
   !  question found
   ibuff = ibuff(11:40)
   !  get name of attribute
   CALL zljust(ibuff)
   WRITE(atnam, 99002)(ibuf1(i), i = 1, 6)

   !  + + + OUTPUT FORMATS + + +
   99002 FORMAT(78A1)
   IF (atnam/=" ") THEN
      !     attribute name found, now get index
      ibuff = ibuff(7:40)
      itmp = strfnd(i40, ibuf1, i5, chind)
      IF (itmp > 0) THEN
         !        INDEX found, get the value
         xbuff = ibuff(itmp + 5:40)
         ibuff = xbuff
         i = lenstr(i40, ibuf1)
         atind = chrint(i, ibuf1)
         IF (atind == 0) THEN
            !           no INDEX number
            tbuff = "No index number found for attribute " // atnam
            WRITE(99, 99004) tbuff
            Retcod = -151
            ierr = 1
         END IF
      ELSE
         !        invalid group number
         tbuff = "No INDEX found for attribute " // atnam
         WRITE(99, 99004) tbuff
         Retcod = -151
         ierr = 2
      END IF
   ELSE
      !     no attribute name found
      tbuff = "No attribute name found on #ATTRIBUTE record."
      WRITE(99, 99004) tbuff
      Retcod = -151
      ierr = 3
   END IF

   IF (ierr == 0) THEN
      !     check valid dataset and existence of dataset
      latind = atind
      CALL wadnsa(Wdmsfl, dsinit, latind)
      dsinit = 0
      !           attribute already out there
      IF (latind == atind) ierr = 4

      IF (ierr == 0) THEN
         !        put attribute on WDM file
         atcnt = atcnt + 1
         IF (atcnt == 1) THEN
            i = 1
         ELSE
            i = -1
         END IF
         CALL pratim(Wdmsfl, Dsn, Sucifl, atnam, atind, ibuff, cont, Retcod)
      ELSE IF (ierr == 4) THEN
         !        attribute already exists, cant add
         WRITE(99, 99003) atnam, atind
         99003 FORMAT("Attribute ", a6, " (index ", i4, " already exists for dataset", i4)
         Retcod = -151
      END IF
   END IF

   IF (ibuff(1:5)/="#ATTR" .AND. ibuff(1:5)/="  END" .AND. ibuff(1:4)/="END ") THEN
      Loop_1_2: DO
         !        find start of next attribute(or end of data)
         READ(Sucifl, 99001) ibuff
         IF (ibuff(1:5) == "#ATTR" .OR. ibuff(1:5) == "  END" .OR. ibuff(1:4) == "END ") THEN
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF
   !         all done
   IF (ibuff(1:4) == "END " .OR. ibuff(1:5) == "  END") cont = 0

   IF (cont > 0) GOTO 100

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(a40)
   99004 FORMAT(1X, a78)

END SUBROUTINE prwmai


SUBROUTINE pratim(Wdmsfl, Dsn, Sucifl, Atnam, Atind, Obuff, Cont, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  import attribute data information for an attribute group

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Sucifl
   CHARACTER(6), INTENT(IN) :: Atnam
   INTEGER, INTENT(IN) :: Atind
   CHARACTER(40), INTENT(OUT) :: Obuff
   INTEGER, INTENT(OUT) :: Cont
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - dataset number on WDM file
   !  SUCIFL - Fortrn unit number for sequential message file
   !  ATNAM  - attribute name
   !  ATIND  - attribute index
   !  OBUFF  - output buffer, returns last line read to calling routine
   !  CONT   - flag indicating to continue reading sequential file
   !  (0 - end of dataset, 1 - more info to read)
   !  RETCOD - return code -  0 - no problem,
   !  -151 - errors found and reported on unit 99

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(5), SAVE :: cend
   CHARACTER(1), DIMENSION(1), SAVE :: comma
   CHARACTER(1), DIMENSION(10, 10), SAVE :: dstyp
   INTEGER, SAVE :: i0, i1, i10, i130, i5

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: atlen, attyp, atupd, i, id, idef, ilen, ipos, itmp, j, l, nxtfg
   INTEGER, DIMENSION(10) :: atuse
   CHARACTER(1), DIMENSION(130) :: ibuf1
   CHARACTER(130) :: ibuff, xbuff
   INTEGER, DIMENSION(2) :: ival
   REAL :: rdef, rmax, rmin
   CHARACTER(78) :: tbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ibuf1, ibuff)
   EQUIVALENCE(rdef, idef), (rmin, ival(1)), (rmax, ival(2))

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint, lenstr, strfnd, wattcl, watwdc

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i5, i10, i130/0, 1, 5, 10, 130/
   DATA cend, comma/"E", "N", "D", " ", "D", ","/
   DATA dstyp/"T", "I", "M", "E", "S", "E", "R", "I", "E", "S", "T", "A", "B", "L", "E", " ", " ", &
         &" ", " ", " ", "S", "C", "H", "E", "M", "A", "T", "I", "C", " ", "P", "R", "O", "J", "E",&
         &"C", "T", " ", " ", " ", "V", "E", "C", "T", "O", "R", " ", " ", " ", " ", "R", "A", "S",&
         &"T", "E", "R", " ", " ", " ", " ", "S", "P", "A", "C", "E", "-", "T", "I", "M", "E", "A",&
         &"T", "T", "R", "I", "B", "U", "T", "E", " ", "M", "E", "S", "S", "A", "G", "E", " ", " ",&
         &" ", " ", " ", " ", " ", " ", " ", " ", " ", " ", " "/

   !  + + + EXTERNALS + + +
   EXTERNAL pradit, wadadi, zipi, zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nxtfg = 0
   atupd = 0
   attyp = 0
   atlen = 0
   CALL zipi(i10, i0, atuse)

   !  start by putting attribute name and index on WDM file
   READ(Atnam, 99002) ival(1), itmp
   99002 FORMAT(a4, a2)
   ival(1) = 0
   DO i = 4, 1, -1
      ival(1) = ival(1) * 256 + mod(ichar(Atnam(i:i)), 128)
   END DO
   itmp = mod(ichar(Atnam(6:6)), 128) * 256 + mod(ichar(Atnam(5:5)), 128)

   !  put second part of name and index into same word
   ival(2) = watwdc(itmp, Atind)
   id = 1
   i = 2
   CALL wadadi(Wdmsfl, Dsn, Atind, id, i1, ibuf1, i, ival)

   !  look for next directive
   100 IF (nxtfg == 0 .OR. ibuf1(1)/="$") THEN
      Loop_1_1: DO
         !        read next record
         READ(Sucifl, 99001) ibuff

         !        + + + INPUT FORMATS + + +
         99001 FORMAT(a130)
         !        left justify
         CALL zljust(ibuff)
         IF (ibuf1(1) == "$" .OR. ibuf1(1) == "#" .OR. strfnd(i10, ibuf1, i5, cend)/=0) THEN
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF
   !  processing current directive
   nxtfg = 0
   !  which directive
   IF (ibuff(1:5) == "$TYPE") THEN
      !     attribute type
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      IF (ibuf1(1) == "I") THEN
         attyp = 1
      ELSE IF (ibuf1(1) == "R") THEN
         attyp = 2
      ELSE IF (ibuf1(1) == "C") THEN
         attyp = 3
      ELSE IF (ibuf1(1) == "D") THEN
         attyp = 4
      END IF
   ELSE IF (ibuff(1:8) == "$LENGTH") THEN
      !     attribute length
      ibuff = ibuff(8:80)
      CALL zljust(ibuff)
      atlen = chrint(lenstr(i130, ibuf1), ibuf1)
   ELSE IF (ibuff(1:5) == "$DESC") THEN
      !     attribute description
      id = 6
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      CALL wadadi(Wdmsfl, Dsn, Atind, id, i130, ibuf1, i1, ival)
   ELSE IF (ibuff(1:7) == "$UPDATE") THEN
      !     update attribute if data exists
      atupd = 1
   ELSE IF (ibuff(1:9) == "$REQUIRED") THEN
      !     required for dataset types specified
      ibuff = ibuff(10:130)
      Loop_1_2: DO
         !        parse dataset type out of buffer
         CALL zljust(ibuff)
         ilen = strfnd(i130, ibuf1, i1, comma)
         !             last dataset type in list
         IF (ilen == 0) ilen = lenstr(i130, ibuf1)
         i = 100
         ipos = strfnd(i, dstyp, ilen - 1, ibuf1)
         IF (ipos > 0) THEN
            !           dataset type found among valid types
            i = (ipos - 1) / 10 + 1
            atuse(i) = 2
         END IF
         xbuff = ibuff(ilen + 1:130)
         ibuff = xbuff
         IF (lenstr(i130, ibuf1) <= 0) EXIT Loop_1_2
      END DO Loop_1_2
   ELSE IF (ibuff(1:9) == "$OPTIONAL") THEN
      !     optional for dataset type specified
      ibuff = ibuff(10:80)
      Loop_1_3: DO
         !        parse dataset type out of buffer
         CALL zljust(ibuff)
         ilen = strfnd(i130, ibuf1, i1, comma)
         !             last dataset type in list
         IF (ilen == 0) ilen = lenstr(i130, ibuf1)
         i = 100
         ipos = strfnd(i, dstyp, ilen - 1, ibuf1)
         IF (ipos > 0) THEN
            !           dataset type found among valid types
            i = (ipos - 1) / 10 + 1
            atuse(i) = 1
         END IF
         xbuff = ibuff(ilen + 1:130)
         ibuff = xbuff
         IF (lenstr(i130, ibuf1) <= 0) EXIT Loop_1_3
      END DO Loop_1_3
   ELSE IF (ibuff(1:5) == "$HELP") THEN
      ibuff = ibuff(6:80)
      CALL zljust(ibuff)
      id = 7
      CALL pradit(Sucifl, Wdmsfl, Dsn, Atind, id, i130, ibuf1, nxtfg)
   ELSE IF (ibuff(1:8) == "$DEFAULT") THEN
      !     default value
      id = 5
      ibuff = ibuff(9:80)
      CALL zljust(ibuff)
      l = lenstr(i130, ibuf1)
      IF (attyp == 1) THEN
         !        store as integer
         idef = chrint(l, ibuf1)
      ELSE
         !        store as real
         rdef = chrdec(l, ibuf1)
      END IF
      ival(1) = idef
      CALL wadadi(Wdmsfl, Dsn, Atind, id, i1, ibuf1, i1, ival)
      ival(1) = 0
   ELSE IF (ibuff(1:6) == "$RANGE") THEN
      !     attribute range
      id = 8
      ibuff = ibuff(7:80)
      CALL zljust(ibuff)
      j = index(ibuff, ":")
      IF (j < 1) THEN
         !        bad range or type not set
         tbuff = "ERROR: problem with _RANGE record"
         WRITE(99, 99003) tbuff
         tbuff = "Record is >> " // ibuff(1:65)
         WRITE(99, 99003) tbuff
         WRITE(99, *)
         Retcod = -151
      ELSE
         !        min value
         ibuff(j:j) = " "
         l = lenstr(j, ibuf1)
         IF (attyp == 1) THEN
            !           store as integer
            ival(1) = chrint(l, ibuf1)
         ELSE
            !           store as real
            rmin = chrdec(l, ibuf1)
         END IF
         xbuff = ibuff(j + 1:80)
         ibuff = xbuff
         !        max value
         CALL zljust(ibuff)
         i = 10
         l = lenstr(i, ibuf1)
         IF (attyp == 1) THEN
            !           store as integer
            ival(2) = chrint(l, ibuf1)
            IF (ival(2) < ival(1) .AND. ival(2) > -999) THEN
               !              invalid range values
               tbuff = "ERROR: Invalid Range values."
               WRITE(99, 99003) tbuff
               WRITE(99, 99004) ival(1), ival(2)
               99004 FORMAT(" Minimum =", i8, "    Maximum =", i8)
               WRITE(99, *)
               Retcod = -151
            END IF
         ELSE
            !           store as real
            rmax = chrdec(l, ibuf1)
            IF (rmax < rmin .AND. rmax > -998.0) THEN
               !              invalid range values
               tbuff = "ERROR: Invalid Range values."
               WRITE(99, 99003) tbuff
               WRITE(99, 99005) rmin, rmax
               99005 FORMAT(" Minimum =", f10.2, "    Maximum =", f10.2)
               WRITE(99, *)
               Retcod = -151
            END IF
         END IF
         i = 2
         id = 3
         CALL wadadi(Wdmsfl, Dsn, Atind, id, i1, ibuf1, i, ival)
      END IF
   ELSE IF (ibuff(1:6) == "$VALID") THEN
      !     valid attribute values
      ibuff = ibuff(7:80)
      CALL zljust(ibuff)
      id = 4
      CALL pradit(Sucifl, Wdmsfl, Dsn, Atind, id, i130, ibuf1, nxtfg)
   ELSE IF (strfnd(i10, ibuf1, i5, cend) == 0 .AND. ibuf1(1)/="#") THEN
      !     not end of group, directive not importable
      tbuff = "ERROR: The following record is not" // " recognized as a directive."
      WRITE(99, 99003) tbuff
      tbuff = "Record is >> " // ibuff(1:65)
      WRITE(99, 99003) tbuff
      WRITE(99, *)
      Retcod = -151
   END IF

   IF (ibuf1(1)/="#" .AND. strfnd(i10, ibuf1, i5, cend) == 0) GOTO 100

   !  make sure integer parameters get put on
   IF (attyp == 0 .OR. atlen == 0) THEN
      !     problems, haven't specified required info
      tbuff = "ERROR: Attribute Type and/or Length not specified."
      WRITE(99, 99003) tbuff
      WRITE(99, 99006) Atind, attyp, atlen
      99006 FORMAT("        Index:", i5, " Type:", i5, " Length:", i5)
      WRITE(99, *)
      Retcod = -151
   END IF
   !  add info to WDM file
   id = 2
   ival(1) = wattcl(attyp, atlen, atuse, atupd)
   CALL wadadi(Wdmsfl, Dsn, Atind, id, i1, ibuf1, i1, ival)

   !  end of dataset?
   IF (strfnd(i10, ibuf1, i5, cend) > 0) Cont = 0
   Obuff = ibuff(1:40)

   !  + + + OUTPUT FORMATS + + +
   99003 FORMAT(1X, a78)

END SUBROUTINE pratim


SUBROUTINE pradit(Sucifl, Wdmsfl, Dsn, Atind, Id, Ilen, Ibuf1, Nxtfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  put text from any id of attribute information on WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Sucifl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Atind
   INTEGER, INTENT(IN) :: Id
   INTEGER, INTENT(IN) :: Ilen
   CHARACTER(1), INTENT(INOUT), DIMENSION(Ilen) :: Ibuf1
   INTEGER, INTENT(INOUT) :: Nxtfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  SUCIFL - Fortran unit number for sequential message file
   !  WDMSFL - Fortran unit number for WDM file
   !  DSN    - dataset number on WDM file
   !  ATIND  - attribute number to put on WDM file
   !  ID     - id for portion of attribute being stored
   !  ILEN   - length of buffer being stored
   !  IBUFF  - buffer of character data to store
   !  NXTFG  - flag for calling program indicating a read is needed

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(5), SAVE :: cend
   INTEGER, SAVE :: i1, i10, i5

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i
   INTEGER, DIMENSION(1) :: idum

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1, i5, i10/1, 5, 10/
   DATA cend/"E", "N", "D", " ", "D"/

   !  + + + EXTERNALS + + +
   EXTERNAL wadadi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   idum(1) = 0

   !       info begins on this line
   IF (lenstr(Ilen, Ibuf1) > 0) CALL wadadi(Wdmsfl, Dsn, Atind, Id, Ilen, Ibuf1, i1, idum)
   Loop_1_1: DO

      !     continue to look for more info
      READ(Sucifl, 99001)(Ibuf1(i), i = 1, Ilen)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(130A1)
      IF (Ibuf1(1) == "$" .OR. Ibuf1(1) == "#" .OR. Ibuf1(1) == "_" .OR. strfnd(i10, Ibuf1, i5, &
            cend)/=0) &
            & THEN
         !        done with this info
         Nxtfg = 1
      ELSE
         !        add info
         CALL wadadi(Wdmsfl, Dsn, Atind, Id, Ilen, Ibuf1, i1, idum)
      END IF
      IF (Nxtfg/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE pradit


SUBROUTINE prwmxi(Messfl, Wdmsfl, Sucifl, Dsn, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MXTROW = 300, MXTLEN = MXTROW * 20

   !  + + + PURPOSE + + +
   !  import WDM table data from sequential file to WDMSFL

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sucifl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  WDMSFL - Fortran unit number of WDM file
   !  SUCIFL - Fortran unit number of sequential file
   !  DSN    - data set number to write timser data on
   !  RETCOD - return code from data import operation

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(3), SAVE :: cdat, cend, cext, cmai, cstar

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aclu, aflds, agrp, aspa, bflds, bspa, datflg, endfg, ffld, fspa, i, i1, i3, i80, &
         & ifld, ipos, j, lret, mxpos, nrow, tabind, tclu, tflds, tgrp, tgrppt, tspa, valfg
   INTEGER, DIMENSION(30) :: acol, alen, tcol, tlen
   INTEGER, DIMENSION(4) :: anum, tnum, xnum
   CHARACTER(1), DIMENSION(30) :: atyp, ttyp
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(2) :: mfid
   CHARACTER(16) :: mtbnam, tabnam
   REAL, DIMENSION(MXTLEN) :: rbuff
   CHARACTER(1), DIMENSION(80, MXTROW) :: tbuff

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cext/"E", "X", "T"/
   DATA cend/"E", "N", "D"/
   DATA cmai/"M", "A", "I"/
   DATA cdat/"D", "A", "T"/
   DATA cstar/"*", "*", "*"/

   !  + + + EXTERNALS + + +
   EXTERNAL wdtbtm, wtbcln, wtbcod, wtbput, wtbspa, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i3 = 3
   i80 = 80
   blnk = " "

   lret = 0
   !  backspace one line to get needed table parameters
   100 BACKSPACE(Sucifl)
   READ(Sucifl, 99001) tabnam, tabind, mfid, tclu, tgrp, nrow

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(14X, a16, 6X, i4, 7X, 2A1, 3(6X, i4))
   !  now get table info from message file
   CALL wdtbtm(Messfl, mfid, tclu, tgrp, Wdmsfl, Dsn, tabind, nrow, tflds, tnum, ttyp, tlen, tcol, &
         & tspa, mtbnam, tgrppt, aflds, anum, atyp, alen, acol, aspa, aclu, agrp, Retcod)
   IF (Retcod == 0) THEN
      !     table info retrieved ok
      IF (mtbnam/=tabnam) THEN
         !        problem with table names
         Retcod = -33
      ELSE IF (aclu > 0) THEN
         !        get info about table extension
         datflg = 2
         CALL zipc(i80, blnk, tbuff)
         Loop_1_1: DO
            !           loop till beginning of extension data
            READ(Sucifl, 99002)(tbuff(j, 1), j = 1, 80)
            IF (strfnd(i3, tbuff(5, 1), i3, cext)/=0) THEN
               DO
                  !                 read extension data from import file
                  !                 loop till done reading headers (***)
                  READ(Sucifl, 99002)(tbuff(j, 1), j = 1, 80)
                  IF (strfnd(i80, tbuff(1, 1), i3, cstar) <= 0) THEN
                     !                    may need to adjust column numbers
                     CALL wtbcln(aflds, alen, acol)
                     !                    80 char buffers at a time
                     ifld = 1
                     mxpos = 80
                     ffld = 1
                     fspa = 1
                     DO
                        !                       see if this field will fit in buffer
                        ipos = acol(ifld) + alen(ifld) - 1
                        IF (ipos > mxpos .OR. ifld == aflds) THEN
                           !                          not enough room in buffer or end of fields,
                           !                          get a block of associated data
                           IF (ipos > mxpos .AND. ifld > ffld) THEN
                              !                             dont include this fields space
                              ifld = ifld - 1
                           ELSE IF (ipos > mxpos) THEN
                              !                             field will not fit in buffer
                              WRITE(99, 99005) tabnam, tabind, ifld
                              alen(ifld) = 80
                              lret = -34
                           END IF
                           bflds = ifld - ffld + 1
                           !                          determine space for this buffer of data
                           CALL wtbspa(bflds, atyp(ffld), alen(ffld), bspa, xnum)
                           !                          convert extension data to internal format
                           CALL wtbcod(bflds, i1, bspa, alen(ffld), atyp(ffld), acol(ffld), tbuff, &
                                 & MXTLEN, rbuff, Retcod)
                           !                          write buffer of extension data to the WDM file
                           CALL wtbput(Wdmsfl, Dsn, tabnam, tabind, datflg, i1, i1, fspa, bspa, &
                                 & rbuff, Retcod)
                           IF (ipos > mxpos) THEN
                              !                             more table to process, update positions
                              ! in table
                              ffld = ifld + 1
                              fspa = fspa + bspa
                              mxpos = acol(ffld) + 80 - 1
                              !                             read next record of extension data
                              READ(Sucifl, 99002)(tbuff(j, 1), j = 1, 80)
                           END IF
                        END IF
                        !                       increment field number
                        ifld = ifld + 1
                        IF (ifld > aflds) THEN
                           DO
                              !                             loop till end of extension data
                              READ(Sucifl, 99002)(tbuff(j, 1), j = 1, 80)
                              IF (strfnd(i3, tbuff(5, 1), i3, cend)/=0) EXIT Loop_1_1
                           END DO
                        END IF
                     END DO
                  END IF
               END DO
            END IF
         END DO Loop_1_1
      END IF
      IF (Retcod/=0) THEN
         !        write bad record
         WRITE(99, 99003) Retcod

         !        + + + OUTPUT FORMATS + + +
         99003 FORMAT("Return code from extension add:", i4)
      ELSE
         !        now do the main table
         datflg = 1
         Loop_1_3: DO
            !           loop till beginning of table data
            READ(Sucifl, 99002)(tbuff(j, 1), j = 1, 80)
            IF (strfnd(i3, tbuff(5, 1), i3, cmai)/=0) THEN
               !              read main table data from import file
               !              may need to adjust column numbers
               CALL wtbcln(tflds, tlen, tcol)
               !              80 char buffers at a time
               ifld = 1
               mxpos = 80
               ffld = 1
               fspa = 1
               endfg = 0
               DO
                  !                 see if this field will fit in buffer
                  ipos = tcol(ifld) + tlen(ifld) - 1
                  IF (ipos > mxpos .OR. ifld == tflds) THEN
                     !                    not enough room in buffer or end of fields,
                     !                    get a block of main data
                     CALL zipc(i80 * nrow, blnk, tbuff)
                     IF (ipos > mxpos .AND. ifld > ffld) THEN
                        !                       dont include this fields space
                        ifld = ifld - 1
                     ELSE IF (ipos > mxpos) THEN
                        !                       field will not fit in buffer
                        WRITE(99, 99005) tabnam, tabind, ifld
                        tlen(ifld) = 80
                        lret = -34
                     END IF
                     bflds = ifld - ffld + 1
                     !                    determine space for this buffer of data
                     CALL wtbspa(bflds, ttyp(ffld), tlen(ffld), bspa, xnum)
                     i = 1
                     Loop_3_2: DO
                        !                       read next main data record
                        READ(Sucifl, 99002)(tbuff(j, i), j = 1, 80)
                        !                       check for comment record ('***')
                        valfg = strfnd(i80, tbuff(1, i), i3, cstar)
                        !                       check for end of data
                        endfg = strfnd(i3, tbuff(5, i), i3, cend)
                        !                   record of data (no '***' found)
                        IF (valfg == 0) i = i + 1
                        IF (endfg/=0 .OR. i > nrow) THEN
                           IF (endfg > 0) THEN
                              !                             end of data reached early, problem
                              lret = -35
                              WRITE(99, 99006) tabnam, tabind
                              99006 FORMAT("For table name ", a16, " index", i5, &
                                    &" end of data was reached prematurely.")
                              !                   store any data that has been successfully read
                              IF (i > 1) nrow = i - 1
                           END IF
                           IF (ffld > 1) THEN
                              !                             info beyond 1st 80 chars, need to adjust
                              ! starting columns
                              DO j = bflds, 1, -1
                                 !                                subtract starting column of 1st
                                 ! field from all fields
                                 tcol(ffld + j - 1) = tcol(ffld + j - 1) - tcol(ffld) + 1
                              END DO
                           END IF
                           !                          convert table data to internal format
                           CALL wtbcod(bflds, nrow, bspa, tlen(ffld), ttyp(ffld), tcol(ffld), &
                                 & tbuff, MXTLEN, rbuff, Retcod)
                           !                          write main table to the WDM file
                           CALL wtbput(Wdmsfl, Dsn, tabnam, tabind, datflg, i1, nrow, fspa, bspa, &
                                 & rbuff, Retcod)
                           IF (Retcod/=0) THEN
                              !                             write bad RETCOD
                              WRITE(99, 99004) Retcod
                              99004 FORMAT("Return code from main data add:", i4)
                           END IF
                           IF (ipos > mxpos) THEN
                              !                             more table to process, update positions
                              ! in table
                              ffld = ifld + 1
                              fspa = fspa + bspa
                              mxpos = tcol(ffld) + 80 - 1
                           END IF
                           EXIT Loop_3_2
                        END IF
                     END DO Loop_3_2
                  END IF
                  !                 increment field number
                  ifld = ifld + 1
                  IF (ifld > tflds .OR. endfg/=0) EXIT Loop_1_3
               END DO
            END IF
         END DO Loop_1_3
      END IF
   ELSE
      !     problem retrieving table template info
      WRITE(99, 99007) Retcod
      99007 FORMAT("Problem retrieving template info, return code", i4)
   END IF
   Loop_1_4: DO
      !     loop till end of data
      READ(Sucifl, 99002)(tbuff(j, 1), j = 1, 80)
      IF (strfnd(i3, tbuff(3, 1), i3, cend)/=0) THEN
         DO
            !           read to see if end of DSN or more data
            READ(Sucifl, 99002)(tbuff(j, 1), j = 1, 80)
            IF (strfnd(i3, tbuff(3, 1), i3, cdat)/=0 .OR. strfnd(i3, tbuff(1, 1), i3, cend)/=0) THEN

               IF (strfnd(i3, tbuff(3, 1), i3, cdat) > 0) GOTO 100

               !       had some problems other than template get and data put
               IF (Retcod == 0 .AND. lret/=0) Retcod = lret
               EXIT Loop_1_4
            END IF
         END DO
      END IF
   END DO Loop_1_4
   99002 FORMAT(80A1)
   99005 FORMAT("For table index", i5, " field", i3, &
         &"could not be completely stored (length set to 80.")

END SUBROUTINE prwmxi
