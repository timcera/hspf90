!

SUBROUTINE gisrea(File, Rdbfg, Expfg, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXTS.INC'
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(5) :: File
   INTEGER, INTENT(IN), DIMENSION(5) :: Rdbfg
   INTEGER, INTENT(IN) :: Expfg
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: ccon, csen
   CHARACTER(1), DIMENSION(256) :: chr1
   CHARACTER(120) :: chr120
   CHARACTER(8), DIMENSION(2) :: cname
   CHARACTER(80) :: ctxt80
   INTEGER :: found, i, init, itype, j, tmpdsn
   REAL, DIMENSION(MXLAND) :: rtemp
   EXTERNAL rdbexp, tsdsm, tsespc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     read input gis files into common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     RETCOD - return code from gis read routine
   !     FILE   - array of input file unit numbers
   !     EXPFG  - expert system flag, used to model land surface response
   !     RDBFG  - files are rdb format flag

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +
   !     CHARACTER*1   TXT1(80)

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +
   99008 FORMAT(20X, 14A10)
   99009 FORMAT(80X)

   !     + + + END SPECIFICATIONS + + +

   Retcod = 0

   !      write(*,*) 'in gisrea',file
   !     array of reach names, met segments assoc with each reach
   !     also length of reach and change in water elevation
   NReach = 0
   IF (Rdbfg(2) == 0) THEN
      !       regular text file
      !       read header
      READ(File(2), 99006, END=100, ERR=500) ctxt80
      !       read units line
      READ(File(2), 99006, END=100, ERR=500) ctxt80
   ELSE IF (Rdbfg(2) == 1) THEN
      Loop_1_1: DO
         !       rdb file, read headers
         READ(File(2), 99010, END=100, ERR=500) chr1
         IF (chr1(1)/="/" .OR. chr1(2)/="*") THEN
            itype = 2
            init = 1
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF
   DO
      IF (Rdbfg(2) == 0) THEN
         !         do straight read
         READ(File(2), 99001, END=100, ERR=500) chr120
      ELSE IF (Rdbfg(2) == 1) THEN
         !         need to read and then expand out
         IF (init == 0) READ(File(2), 99010, END=100, ERR=500) chr1
         init = 0
         CALL rdbexp(itype, chr1, chr120)
      END IF
      !       write(99,*) CHR120
      READ(chr120, 99003, ERR=500) CRch(NReach + 1), RChmet(NReach + 1), LEn(NReach + 1), &
            & DElth(NReach + 1), UPelev(NReach + 1), DNelev(NReach + 1), &
            & UPlat(NReach + 1), UPlon(NReach + 1), DNlat(NReach + 1), &
            & DNlon(NReach + 1)
      99003 FORMAT(a12, 3X, i5, 2F10.3, 2F10.2, 4F10.5)
      !       write(99,*) CRCH(NREACH+1),
      !    1      RCHMET(NREACH+1),LEN(NREACH+1),DELTH(NREACH+1),
      !    2      UPELEV(NREACH+1),DNELEV(NREACH+1),UPLAT(NREACH+1),
      !    3      UPLON(NREACH+1),DNLAT(NREACH+1),DNLON(NREACH+1)
      NReach = NReach + 1
   END DO

   !     array of reach to reach connections
   100 NRconn = 0
   NUmext = 0
   IF (Rdbfg(1) == 0) THEN
      !       regular text file
      !       read header line
      READ(File(1), 99006, END=200, ERR=500) ctxt80
   ELSE IF (Rdbfg(1) == 1) THEN
      Loop_1_2: DO
         !       rdb file, read headers
         READ(File(1), 99010, END=200, ERR=500) chr1
         IF (chr1(1)/="/" .OR. chr1(2)/="*") THEN
            itype = 1
            init = 1
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF
   DO
      IF (Rdbfg(1) == 0) THEN
         !         do straight read
         READ(File(1), 99001, END=200, ERR=500) chr120
      ELSE IF (Rdbfg(1) == 1) THEN
         !         need to read and then expand out
         IF (init == 0) READ(File(1), 99010, END=200, ERR=500) chr1
         init = 0
         CALL rdbexp(itype, chr1, chr120)
      END IF
      READ(chr120, 99002, ERR=500) cname
      99002 FORMAT(a8, 2X, a8)
      !       write(99,*) CNAME(1),CNAME(2)
      NRconn = NRconn + 1
      R2rcon(NRconn, 1) = 0
      R2rcon(NRconn, 2) = 0
      DO i = 1, NReach
         !         store the sequential reach number
         !           this is the upstream reach
         IF (CRch(i) == cname(1)) R2rcon(NRconn, 1) = i
         !           this is the downstream reach
         IF (CRch(i) == cname(2)) R2rcon(NRconn, 2) = i
      END DO
      IF (R2rcon(NRconn, 1) == 0) THEN
         !         did not find this reach in list of reach names
         !         is it an observed flow data set?
         ccon = "FLOW    "
         csen = "OBSERVED"
         !         see if we have one of these in wdm file
         CALL tsespc(csen, cname(1), ccon)
         tmpdsn = 0
         CALL tsdsm(tmpdsn)
         IF (tmpdsn > 0) THEN
            !           must be an external source
            NUmext = NUmext + 1
            EXtsrc(NUmext, 1) = tmpdsn
            EXtsrc(NUmext, 2) = R2rcon(NRconn, 2)
            CExtsr(NUmext) = cname(1)
         END IF
         NRconn = NRconn - 1
      END IF
   END DO

   !     array of land use names, perv/imperv for each land use,
   !     other parameters specified in headings
   200 IF (File(3) > 0 .AND. Expfg == 1) THEN
      NLandu = 0
      IF (Rdbfg(3) == 0) THEN
         !         regular text file
         !         read header
         READ(File(3), 99006, END=300, ERR=500) ctxt80
         !         read units line
         READ(File(3), 99006, END=300, ERR=500) ctxt80
      ELSE IF (Rdbfg(3) == 1) THEN
         Loop_1_3: DO
            !         rdb file, read headers
            READ(File(3), 99010, END=300, ERR=500) chr1
            IF (chr1(1)/="/" .OR. chr1(2)/="*") THEN
               itype = 3
               init = 1
               EXIT Loop_1_3
            END IF
         END DO Loop_1_3
      END IF
      DO
         IF (Rdbfg(3) == 0) THEN
            !           do straight read
            READ(File(3), 99001, END=300, ERR=500) chr120
         ELSE IF (Rdbfg(3) == 1) THEN
            !           need to read and then expand out
            IF (init == 0) READ(File(3), 99010, END=300, ERR=500) chr1
            init = 0
            CALL rdbexp(itype, chr1, chr120)
         END IF
         READ(chr120, 99004, ERR=500) CLand(NLandu + 1), LAndpi(NLandu + 1)
         99004 FORMAT(a12, 3X, i5)
         NLandu = NLandu + 1
      END DO
   ELSE
      !       take defaults
      NLandu = 1
      CLand(1) = "GENERAL"
      LAndpi(1) = 1
   END IF

   !     array of areas of each land use contrib to each reach
   300 IF (Rdbfg(4) == 0) THEN
      !       regular text file
      !       read header line
      READ(File(4), 99006, END=400, ERR=500) ctxt80
      !       read units line
      READ(File(4), 99006, END=400, ERR=500) ctxt80
   ELSE IF (Rdbfg(4) == 1) THEN
      Loop_1_4: DO
         !       rdb file, read headers
         READ(File(4), 99010, END=400, ERR=500) chr1
         IF (chr1(1)/="/" .OR. chr1(2)/="*") THEN
            itype = 4
            init = 1
            EXIT Loop_1_4
         END IF
      END DO Loop_1_4
   END IF
   DO
      IF (Rdbfg(4) == 0) THEN
         !         do straight read
         READ(File(4), 99001, END=400, ERR=500) chr120
      ELSE IF (Rdbfg(4) == 1) THEN
         !         need to read and then expand out
         IF (init == 0) READ(File(4), 99010, END=400, ERR=500) chr1
         init = 0
         CALL rdbexp(itype, chr1, chr120)
      END IF
      READ(chr120, 99005, ERR=500) cname(1), (rtemp(j), j = 1, NLandu)
      99005 FORMAT(a8, 2X, 10F10.2)
      !       write(99,*) CHR120
      !       write(99,*) CNAME(1),RTEMP(1)
      found = 0
      DO i = 1, NReach
         !         store area info for sequential reach number
         IF (CRch(i) == cname(1)) THEN
            !           found this reach in list
            found = 1
            DO j = 1, NLandu
               ARealr(j, i) = rtemp(j)
            END DO
         END IF
      END DO
      IF (found == 0 .AND. NUmext > 0) THEN
         !         not found, see if this reach is an external source in rconn table
         DO i = 1, NUmext
            IF (cname(1) == CExtsr(i)) THEN
               !             store this area with the external source record
               RAext(i) = 0.0
               DO j = 1, NLandu
                  RAext(i) = RAext(i) + rtemp(j)
               END DO
            END IF
         END DO
      END IF
   END DO

   !     array of met station names, prec or evap flags
   400 IF (File(5) > 0 .AND. Expfg == 1) THEN
      NMetsg = 0
      NEvap = 0
      IF (Rdbfg(5) == 0) THEN
         !         regular text file
         !         read header line
         READ(File(5), 99006, ERR=500) ctxt80
      ELSE IF (Rdbfg(5) == 1) THEN
         Loop_1_5: DO
            !         rdb file, read headers
            READ(File(5), 99010, END=99999, ERR=500) chr1
            IF (chr1(1)/="/" .OR. chr1(2)/="*") THEN
               itype = 5
               init = 1
               EXIT Loop_1_5
            END IF
         END DO Loop_1_5
      END IF
      DO
         IF (Rdbfg(5) == 0) THEN
            !           do straight read
            READ(File(5), 99001, END=99999, ERR=500) chr120
         ELSE IF (Rdbfg(5) == 1) THEN
            !           need to read and then expand out
            IF (init == 0) READ(File(5), 99010, END=99999, ERR=500) chr1
            init = 0
            CALL rdbexp(itype, chr1, chr120)
         END IF
         READ(chr120, 99007, ERR=500) PRcevp(NMetsg + NEvap + 1), CMets(NMetsg + NEvap + 1)
         99007 FORMAT(i5, 5X, a8)
         IF (PRcevp(NMetsg + NEvap + 1) == 1) THEN
            !           precip data set
            NMetsg = NMetsg + 1
         ELSE
            !           evap data set
            NEvap = NEvap + 1
         END IF
      END DO
   ELSE
      !       take defaults
      NMetsg = 1
      NEvap = 0
      PRcevp(1) = 1
      CMets(1) = "STA1"
   END IF

   RETURN
   !       file read error
   500 Retcod = -1

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a120)
   99006 FORMAT(a80)
   99010 FORMAT(256A1)

   99999 END SUBROUTINE gisrea


SUBROUTINE rdbexp(Itype, Chr1, Chr120)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Itype
   CHARACTER(1), DIMENSION(120) :: Chr1
   CHARACTER(120) :: Chr120
   !
   ! Local variable declarations
   !
   INTEGER :: i, i120, ilen, istr, tabcnt
   INTEGER, EXTERNAL :: lenstr
   EXTERNAL carvar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     expand an rdb record into a character*120 record

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITYPE  - type of rdb record
   !              1 - connection
   !              2 - reach
   !              3 - land use
   !              4 - area
   !              5 - met station
   !     CHR1   - character*1 array of characters from rdb line
   !     CHR120 - character*120 line reformatted without tab characters

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i120 = 120
   Chr120 = " "
   ilen = lenstr(i120, Chr1)
   i = 0
   istr = 1
   tabcnt = 0

   IF (Itype == 1) THEN
      Loop_1_1: DO
         !       connection
         i = i + 1
         IF (ichar(Chr1(i)) == 9) THEN
            !           tab character
            tabcnt = tabcnt + 1
            IF (tabcnt == 1) CALL carvar(i - 1, Chr1(istr), i - 1, Chr120(1:i - 1))
            istr = i + 1
         END IF
         IF (i >= ilen) THEN
            CALL carvar(i - istr + 1, Chr1(istr), i - istr + 1, Chr120(11:i - istr + 11))
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE IF (Itype == 2) THEN
      Loop_1_2: DO
         !       reach
         i = i + 1
         IF (ichar(Chr1(i)) == 9) THEN
            !           tab character
            tabcnt = tabcnt + 1
            IF (tabcnt == 1) THEN
               CALL carvar(i - 1, Chr1(istr), i - 1, Chr120(1:i - 1))
               Chr120(20:20) = "0"
            ELSE IF (tabcnt == 2) THEN
               CALL carvar(i - istr, Chr1(istr), i - istr, Chr120(21:i - istr + 20))
            ELSE IF (tabcnt == 3) THEN
               CALL carvar(i - istr, Chr1(istr), i - istr, Chr120(31:i - istr + 30))
               Chr120(i - istr + 31:i - istr + 31) = "."
            ELSE IF (tabcnt == 4) THEN
               CALL carvar(i - istr, Chr1(istr), i - istr, Chr120(41:i - istr + 40))
               Chr120(i - istr + 41:i - istr + 41) = "."
            ELSE IF (tabcnt == 5) THEN
               CALL carvar(i - istr, Chr1(istr), i - istr, Chr120(51:i - istr + 50))
               Chr120(i - istr + 51:i - istr + 51) = "."
            ELSE IF (tabcnt == 6) THEN
               CALL carvar(i - istr, Chr1(istr), i - istr, Chr120(61:i - istr + 60))
            ELSE IF (tabcnt == 7) THEN
               CALL carvar(i - istr, Chr1(istr), i - istr, Chr120(71:i - istr + 70))
            ELSE IF (tabcnt == 8) THEN
               CALL carvar(i - istr, Chr1(istr), i - istr, Chr120(81:i - istr + 80))
            END IF
            istr = i + 1
         END IF
         IF (i >= ilen) THEN
            CALL carvar(i - istr + 1, Chr1(istr), i - istr + 1, Chr120(91:i - istr + 91))
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   ELSE IF (Itype == 3) THEN
      Loop_1_3: DO
         !       land use
         i = i + 1
         IF (ichar(Chr1(i)) == 9) THEN
            !           tab character
            tabcnt = tabcnt + 1
            IF (tabcnt == 1) CALL carvar(i - 1, Chr1(istr), i - 1, Chr120(1:i - 1))
            istr = i + 1
         END IF
         IF (i >= ilen) THEN
            CALL carvar(i - istr + 1, Chr1(istr), i - istr + 1, Chr120(16:i - istr + 16))
            EXIT Loop_1_3
         END IF
      END DO Loop_1_3
   ELSE IF (Itype == 4) THEN
      Loop_1_4: DO
         !       area
         i = i + 1
         IF (ichar(Chr1(i)) == 9) THEN
            !           tab character
            tabcnt = tabcnt + 1
            IF (tabcnt == 1) CALL carvar(i - 1, Chr1(istr), i - 1, Chr120(1:i - 1))
            istr = i + 1
         END IF
         IF (i >= ilen) THEN
            CALL carvar(i - istr + 1, Chr1(istr), i - istr + 1, Chr120(11:i - istr + 11))
            EXIT Loop_1_4
         END IF
      END DO Loop_1_4
   ELSE IF (Itype == 5) THEN
      Loop_1_5: DO
         !       met stations
         i = i + 1
         IF (ichar(Chr1(i)) == 9) THEN
            !           tab character
            tabcnt = tabcnt + 1
            IF (tabcnt == 1) CALL carvar(i - 1, Chr1(istr), i - 1, Chr120(1:i - 1))
            istr = i + 1
         END IF
         IF (i >= ilen) THEN
            CALL carvar(i - istr + 1, Chr1(istr), i - istr + 1, Chr120(11:i - istr + 11))
            EXIT Loop_1_5
         END IF
      END DO Loop_1_5
   END IF

END SUBROUTINE rdbexp


SUBROUTINE setuci(Ioutle, Iresmf, Irunfg, Ispout, Iunit, Isdati, Iedati, Irninf, Iwdmfl, Iscen, &
      & Iwname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ioutle
   INTEGER, INTENT(IN) :: Iresmf
   INTEGER, INTENT(IN) :: Irunfg
   INTEGER, INTENT(IN) :: Ispout
   INTEGER, INTENT(IN) :: Iunit
   INTEGER, INTENT(IN), DIMENSION(5) :: Isdati
   INTEGER, INTENT(IN), DIMENSION(5) :: Iedati
   CHARACTER(80), INTENT(IN) :: Irninf
   INTEGER, INTENT(IN) :: Iwdmfl
   CHARACTER(8), INTENT(IN) :: Iscen
   CHARACTER(64), INTENT(IN) :: Iwname
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set info in common for making a uci file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IOUTLE - hspf output level
   !     IRESMF - resume flag
   !     IRUNFG - run flag
   !     ISPOUT - special actions output level
   !     IUNIT  - unit system
   !     ISDATI - start date
   !     IEDATI - end date
   !     IRNINF - run info
   !     IWDMFL - wdm file unit number
   !     ISCEN  - new scenario name
   !     IWNAME - wdm file name

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   OUtlev = Ioutle
   REsmfg = Iresmf
   RUnfg = Irunfg
   SPout = Ispout
   DO i = 1, 5
      SDatim(i) = Isdati(i)
      EDatim(i) = Iedati(i)
   END DO
   UNit = Iunit
   RNinfo = Irninf
   WDmsfl = Iwdmfl
   CScen = Iscen
   WDmnam = Iwname

END SUBROUTINE setuci


SUBROUTINE setrat(Fin1)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Fin1
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, k
   CHARACTER(80) :: line
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine reads rating tables for use in creating
   !     FTABLEs for HSPF input.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FIN1   - Fortran unit number of rating curve input file

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + +

   !     + + + END SPECIFICATIONS + + +

   !     zero out buffers
   DO i = 1, MAXRAT
      NUmrow(i) = 0
      ARea(i) = 0.0
      DO j = 1, MAXROW
         DO k = 1, 4
            RAt(i, j, k) = 0.0
         END DO
      END DO
   END DO

   i = 0
   DO

      READ(Fin1, FMT="(A)", ERR=100, END=200) line
      !       write(*,*) line

      IF (line(1:1) == "c" .OR. line(1:1) == "C" .OR. line(1:1) == "#") THEN
         !         comment line, ignore
      ELSE IF (line(1:1) == "r" .OR. line(1:1) == "R") THEN
         !         new rating, get drainage area
         i = i + 1
         READ(line, FMT = "(1X,F9.0)") ARea(i)
         j = 1
         !         read rating records
      ELSE IF (j <= MAXROW) THEN
         !           use new record if array of MAXROW not reached
         READ(line, *, ERR=100)(RAt(i, j, k), k = 1, 4)
         IF (j == 1 .AND. RAt(i, j, 4) > 1E-9) WRITE(99, *) &
               "WARNING: Discharge for first row should" &
               & , " be zero for HSPF FTABLEs."
         NUmrow(i) = j
         j = j + 1
      END IF

      IF (i >= MAXRAT) GOTO 200
   END DO
   !       WRITE(*,*) 'ERROR reading rating number',I
   100 IF (NUmrow(i) <= 1) i = i - 1
   200 NUmrat = i
   !     close file with ratings
   CLOSE(Fin1)

END SUBROUTINE setrat


SUBROUTINE ucrini
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   EXTERNAL zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     init uci create common

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     initialize default land use table
   NLandu = 1
   CLand(1) = "GENERAL"
   LAndpi(1) = 1
   !     initialize default met segment table
   NMetsg = 1
   NEvap = 0
   PRcevp(1) = 1
   CMets(1) = "STA1"

   !     initialize array of output sites to -999
   DO i = 1, MXRCH
      OUtsit(i) = -999
   END DO

   !     initialize output dsn array
   i = 0
   CALL zipi(MXRCH * 10, i, RChdsn)

   DO i = 1, MXLAND
      DO j = 1, MXMET
         !         fraction of segment covered by forest
         FOrest(i, j) = 0.0
         !         lower zone nominal storage
         LZsn(i, j) = 0.01
         !         index to infiltration capacity of soil
         INfilt(i, j) = 0.001
         !         length of assumed overland flow plane
         LSur(i, j) = 1.0
         !         slope of assumed overland flow plane
         SLsur(i, j) = 0.001
         !         groundwater recession parameter
         KVary(i, j) = 0.0
         !         groundwater recession rate
         AGwrc(i, j) = 0.001
         !         interception storage capacity
         CEpsc(i, j) = 0.0
         !         upper zone nominal storage
         UZsn(i, j) = 0.01
         !         mannings n for assumed overland flow plane
         NSur(i, j) = 0.1
         !         interflow infow parameter
         INtfw(i, j) = 0.001
         !         interflow recession parameter
         IRc(i, j) = 0.001
         !         lower zone et parameter
         LZetp(i, j) = 0.0
         !         retention storage capacity of surface
         REtsc(i, j) = 0.0
      END DO
   END DO

   DO i = 1, MXRCH
      !       ftable number for this reach
      FTabno(i) = i
      !       correction to the rchres depth to calculate stage
      STcor(i) = 0.0
      !       weighting factor for hydrologic routing
      KS(i) = 0.0
      !       median diameter of bed sediment
      DB50(i) = 0.01
      !       hydr printout level flag
      R2hydr(i) = 5
      !       pyr printout level flag
      R2pyr(i) = 12
      !       number of exits
      R3nexi(i) = 1
      !       lake flag
      R3lkfg(i) = 0
      !       rchres hydr flags
      R4hyfg(1, i) = 0
      R4hyfg(2, i) = 0
      R4hyfg(3, i) = 0
      R4hyfg(4, i) = 0
      R4hyfg(5, i) = 4
      R4hyfg(6, i) = 0
      R4hyfg(7, i) = 0
      R4hyfg(8, i) = 0
      R4hyfg(9, i) = 0
      R4hyfg(10, i) = 0
      R4hyfg(11, i) = 0
      R4hyfg(12, i) = 0
      R4hyfg(13, i) = 0
      R4hyfg(14, i) = 0
      R4hyfg(15, i) = 1
      R4hyfg(16, i) = 1
      R4hyfg(17, i) = 1
      R4hyfg(18, i) = 1
      R4hyfg(19, i) = 1
   END DO

END SUBROUTINE ucrini


SUBROUTINE ucpext(Inumex, Iextsr, Iraext, Icexts)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inumex
   INTEGER, INTENT(IN), DIMENSION(Inumex, 2) :: Iextsr
   REAL, INTENT(IN), DIMENSION(Inumex) :: Iraext
   CHARACTER(8), INTENT(IN), DIMENSION(Inumex) :: Icexts
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put external source flow info to common
   !     * default values filled in GISREA *

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INUMEX - number of external source flows
   !     IEXTSR - array of data set number and reach it connects to
   !     IRAEXT - array of areas of each external source
   !     ICEXTS - array of names of exernal source locations

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   NUmext = Inumex
   DO i = 1, NUmext
      EXtsrc(i, 1) = Iextsr(i, 1)
      EXtsrc(i, 2) = Iextsr(i, 2)
      CExtsr(i) = Icexts(i)
      RAext(i) = Iraext(i)
   END DO

END SUBROUTINE ucpext


SUBROUTINE ucplin(Indsni, Idsnin, Iareai)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Indsni
   INTEGER, INTENT(IN), DIMENSION(Indsni) :: Idsnin
   REAL, INTENT(IN), DIMENSION(Indsni) :: Iareai
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put local inflow candidate info to common
   !     * default values can be filled using UCIDSN *

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INDSNI - number of local inflow data set candidates
   !     IDSNIN - array of data set number for each local inflow candidates
   !     IAREAI - array of areas of each local inflow candidate

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   NDsnin = Indsni
   DO i = 1, NDsnin
      DSnin(i) = Idsnin(i)
      AReain(i) = Iareai(i)
   END DO

END SUBROUTINE ucplin


SUBROUTINE ucpout(Inr, Iout)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inr
   INTEGER, INTENT(IN), DIMENSION(Inr) :: Iout
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put output site info to common
   !     * default values can be filled using UCIDSN *

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INR    - number of reaches
   !     IOUT   - flag indicating if output is desired here (-999 no, otherwise
   !              base data set for numbering output data sets)

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Inr
      OUtsit(i) = Iout(i)
   END DO

END SUBROUTINE ucpout


SUBROUTINE ucprch(Inr, Icrch, Irchme, Ilen, Idelth, Iupele, Idnele, Iuplat, Iuplon, Idnlat, &
      & Idnlon)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inr
   CHARACTER(12), INTENT(IN), DIMENSION(Inr) :: Icrch
   INTEGER, INTENT(IN), DIMENSION(Inr) :: Irchme
   REAL, INTENT(IN), DIMENSION(Inr) :: Ilen
   REAL, INTENT(IN), DIMENSION(Inr) :: Idelth
   REAL, INTENT(IN), DIMENSION(Inr) :: Iupele
   REAL, INTENT(IN), DIMENSION(Inr) :: Idnele
   REAL, INTENT(IN), DIMENSION(Inr) :: Iuplat
   REAL, INTENT(IN), DIMENSION(Inr) :: Iuplon
   REAL, INTENT(IN), DIMENSION(Inr) :: Idnlat
   REAL, INTENT(IN), DIMENSION(Inr) :: Idnlon
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put reach table info to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INR    - number of reaches
   !     ICRCH  - reach name
   !     IRCHME - array of met segments assoc with each reach
   !     ILEN   - (hspf parm) length of each reach
   !     IDELTH - (hspf parm) diff in elevation for each reach
   !     IUPELE - elevation at upstream end of each reach
   !     IDNELE - elevation at downstream end of each reach
   !     IUPLAT - latitude of upstream end of each reach
   !     IUPLON - longitude of upstream end of each reach
   !     IDNLAT - latitude of downstream end of each reach
   !     IDNLON - longitude of downstream end of each reach

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   NReach = Inr
   DO i = 1, NReach
      CRch(i) = Icrch(i)
      RChmet(i) = Irchme(i)
      LEn(i) = Ilen(i)
      DElth(i) = Idelth(i)
      UPelev(i) = Iupele(i)
      DNelev(i) = Idnele(i)
      UPlat(i) = Iuplat(i)
      UPlon(i) = Iuplon(i)
      DNlat(i) = Idnlat(i)
      DNlon(i) = Idnlon(i)
   END DO

END SUBROUTINE ucprch


SUBROUTINE ucpcon(Inrc, Ir2r)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inrc
   INTEGER, INTENT(IN), DIMENSION(Inrc, 2) :: Ir2r
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put reach connection table info to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INRC   - number of reach to reach connections
   !     IR2R   - array of reach to reach source/target pairs

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   NRconn = Inrc
   DO i = 1, NRconn
      R2rcon(i, 1) = Ir2r(i, 1)
      R2rcon(i, 2) = Ir2r(i, 2)
   END DO

END SUBROUTINE ucpcon


SUBROUTINE ucplan(Inlu, Icland, Ilandp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inlu
   CHARACTER(12), INTENT(IN), DIMENSION(Inlu) :: Icland
   INTEGER, INTENT(IN), DIMENSION(Inlu) :: Ilandp
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put land use table info to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INLU   - number of land uses
   !     ICLAND - array of land use names
   !     ILANDP - array of type of each land use 1-perv, 2-imperv

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   NLandu = Inlu
   DO i = 1, NLandu
      CLand(i) = Icland(i)
      LAndpi(i) = Ilandp(i)
   END DO

END SUBROUTINE ucplan


SUBROUTINE ucpare(Inlu, Inr, Iarea)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inlu
   INTEGER, INTENT(IN) :: Inr
   REAL, INTENT(IN), DIMENSION(Inlu, Inr) :: Iarea
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put area table info to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INLU   - number of land uses
   !     INR    - number of reaches
   !     IAREA  - array of areas of each land use contributing to each reach

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO j = 1, Inr
      DO i = 1, Inlu
         ARealr(i, j) = Iarea(i, j)
      END DO
   END DO

END SUBROUTINE ucpare


SUBROUTINE ucpmet(Inmet, Inevap, Ipe, Icmets)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inmet
   INTEGER, INTENT(IN) :: Inevap
   INTEGER, INTENT(IN), DIMENSION(Inmet + Inevap) :: Ipe
   CHARACTER(8), INTENT(IN), DIMENSION(Inmet + Inevap) :: Icmets
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put met table info to common

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INMET  - number of met segments
   !     INEVAP - number of evap data sets
   !     IPE    - array of flags indicating if this is a precip or evap segment
   !     ICMETS - array of met station names

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   NMetsg = Inmet
   NEvap = Inevap
   DO i = 1, Inmet + Inevap
      PRcevp(i) = Ipe(i)
      CMets(i) = Icmets(i)
   END DO

END SUBROUTINE ucpmet


SUBROUTINE ucprat(Imxrow, Inrat, Inumr, Iarea, Irat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Imxrow
   INTEGER, INTENT(IN) :: Inrat
   INTEGER, INTENT(IN), DIMENSION(Inrat) :: Inumr
   REAL, INTENT(IN), DIMENSION(Inrat) :: Iarea
   REAL, INTENT(IN), DIMENSION(Inrat, Imxrow, 4) :: Irat
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, k
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put rating curve info to common block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IMXROW - max number of rows in a rating curve
   !     INRAT  - number of rating curves
   !     INUMR  - number of rows in each rating curve
   !     IAREA  - area associated with each rating curve
   !     IRAT   - rating curve data

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + +

   !     + + + END SPECIFICATIONS + + +

   NUmrat = Inrat
   DO i = 1, NUmrat
      NUmrow(i) = Inumr(i)
      ARea(i) = Iarea(i)
      DO j = 1, NUmrow(i)
         DO k = 1, 4
            RAt(i, j, k) = Irat(i, j, k)
         END DO
      END DO
   END DO

END SUBROUTINE ucprat
