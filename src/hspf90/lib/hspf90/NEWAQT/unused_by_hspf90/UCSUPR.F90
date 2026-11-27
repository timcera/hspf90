!

SUBROUTINE umakpr(Cscen, Outlev, Resmfg, Runfg, Spout, Unit, Sdatim, Edatim, Rninfo, Expfg, &
      & Wdmnam, Wdmsfl, Uftab, Files, Rdbfg, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(IN) :: Cscen
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Resmfg
   INTEGER, INTENT(IN) :: Runfg
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Unit
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   CHARACTER(80), INTENT(IN) :: Rninfo
   INTEGER, INTENT(IN) :: Expfg
   CHARACTER(64), INTENT(IN) :: Wdmnam
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Uftab
   INTEGER, INTENT(IN), DIMENSION(5) :: Files
   INTEGER, INTENT(IN), DIMENSION(5) :: Rdbfg
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: lexpfg
   EXTERNAL chkrch, cuarea, gisrea, setrat, setuci, ucidsn, ucrini, ucsdsn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     supervisor subroutine to prepare to create a uci file
   !     from gis output files

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CSCEN  - scenario name
   !     RETCOD - return code from uci creation  1 - misordered reaches
   !     RDBFG  - files are rdb format flag
   !     OUTLEV - hspf output level
   !     RESMFG - resume flag
   !     RUNFG  - run flag
   !     SPOUT  - special actions output level
   !     UNIT   - unit system
   !     SDATIM - start date
   !     EDATIM - end date
   !     RNINFO - run info
   !     WDMNAM - name of wdm file
   !     WDMSFL - wdm file unit number
   !     UFTAB  - ftable rating curves file unit number
   !     EXPFG  - expert system flag
   !     FILES  - array of file unit numbers
   !              1 - reach connection table
   !              2 - reach table name
   !              3 - land use table
   !              4 - area table
   !              5 - met station table

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   lexpfg = Expfg
   !       have all files for doing expert system calibration
   IF (Files(3) > 0 .AND. Files(5) > 0) lexpfg = 1

   !     initialize gis parameters in common
   CALL ucrini

   !     set uci info in common
   CALL setuci(Outlev, Resmfg, Runfg, Spout, Unit, Sdatim, Edatim, Rninfo, Wdmsfl, Cscen, Wdmnam)

   !     set rating curves info in common
   CALL setrat(Uftab)

   !     read gis input files into common
   CALL gisrea(Files, Rdbfg, lexpfg, Retcod)

   !       check for proper reach ordering
   IF (Retcod == 0) CALL chkrch(Retcod)

   IF (Retcod == 0) THEN
      !       calculate cumulative areas
      CALL cuarea

      !       process observed data sets, looking for ext sources and targets
      CALL ucidsn

      !       look for existing simulated data sets
      CALL ucsdsn

   END IF

END SUBROUTINE umakpr


SUBROUTINE umakdo(Messfl, Messu, Outfl, Expfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Messu
   INTEGER :: Outfl
   INTEGER :: Expfg
   !
   ! Local variable declarations
   !
   INTEGER :: i0
   EXTERNAL exsmak, makdsn, ucimak, uciwrt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     supervisor subroutine to create a uci file from gis output files

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     MESSU  - existing error file unit number
   !     OUTFL  - output file unit number
   !     EXPFG  - expert system flag

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0

   !     create simulated data sets where needed
   CALL makdsn(Messfl, Expfg)

   !     perform creation
   CALL ucimak(Messfl, Messu, Expfg)

   !     write out uci file
   CALL uciwrt(Outfl, i0)

   !       create exs file
   IF (Expfg == 1) CALL exsmak

END SUBROUTINE umakdo


SUBROUTINE gissim(Xord, Xperc, Xsmall, Funrch, Funare, Funcon, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXTS.INC'
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Xord
   REAL :: Xperc
   REAL :: Xsmall
   INTEGER :: Funrch
   INTEGER :: Funare
   INTEGER :: Funcon
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: dbglev, i, j, k, nr, rdn, xncon1
   INTEGER, DIMENSION(MXRCH) :: newid, rank, xarea, xdown, xup
   REAL, DIMENSION(MXLAND, MXRCH) :: otaa, xlaa, xtaa
   REAL, DIMENSION(MXRCH) :: xlarea, xtarea
   CHARACTER(12), DIMENSION(MXRCH) :: xname
   INTEGER, DIMENSION(MXRCH, 2) :: xrconn
   EXTERNAL giswrt, simnet
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     supervisor subroutine to simplify the gis reach network

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XORD   - number of upstream segments which defines a segment rank
   !              significant enough to keep, suggested value is 5.
   !     XPERC  - critical percentage of drainage area of the entire basin
   !              at which a new reach is to be created, suggested 0.2
   !     XSMALL - critical percentage of drainage area of the entire basin,
   !              if less than this value a reach is included in the downstream
   !              reach, suggested 0.02
   !     FUNRCH - file unit number for new reach file
   !     FUNARE - file unit number for new area file
   !     FUNCON - file unit number for new connection file
   !     RETCOD - return code from simnet routine

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     calculate cumulative areas and reduce stream network
   dbglev = 5
   CALL simnet(MXRCH, MXLAND, NLandu, dbglev, Xord, Xperc, Xsmall, ARealr, NReach, NRconn, R2rcon, &
         & CRch, LArea, UParea, nr, xncon1, xrconn, xname, xlarea, xtarea, xlaa, xtaa, otaa, &
         & newid, xdown, xup, rank, Retcod)
   OPEN(UNIT = 90, FILE="revrch.txt")

   !     find downstream segment associated with each segment
   !     of original network
   DO i = 1, NReach
      xarea(i) = 0
      j = i
      Loop_2_2: DO
         IF (newid(j) > 0) THEN
            xarea(i) = newid(j)
         ELSE
            rdn = 0
            k = 1
            Loop_3_1: DO
               IF (j == R2rcon(k, 1)) THEN
                  rdn = R2rcon(k, 2)
               ELSE
                  k = k + 1
               END IF
               IF (rdn/=0) THEN
                  j = rdn
                  EXIT Loop_3_1
               END IF
            END DO Loop_3_1
         END IF
         IF (xarea(i)/=0) EXIT Loop_2_2
      END DO Loop_2_2
   END DO

   DO i = 1, NReach
      IF (newid(i) < 1) THEN
         WRITE(90, "(1X,A12,A1,11X,A12)") CRch(i), "0", xname(xarea(i))
      ELSE
         WRITE(90, "(1X,A12,A12,A12)") CRch(i), xname(newid(i)), xname(xarea(i))
      END IF
   END DO
   !       output new version of tables
   IF (Retcod == 0) CALL giswrt(MXRCH, MXLAND, newid, nr, NLandu, xlaa, xname, xdown, xup, xncon1, &
         & xrconn, Funrch, Funare, Funcon)
   CLOSE(UNIT = 90)

END SUBROUTINE gissim


SUBROUTINE ucidsn
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXTS.INC'
   INCLUDE 'CGISIN.INC'
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(8) :: ctmp1
   CHARACTER(8) :: ctmp8
   INTEGER :: dsn, dstype, flag, i, i4, i5, itemp, j, outcnt, retcod, saind, salen, tcode, tstep
   INTEGER, DIMENSION(6) :: edate, sdate, stop, strt
   INTEGER, EXTERNAL :: wdckdt
   EXTERNAL carvar, ckdate, copyi, cvarar, tsdsgn, wdatim, wdbsac, wdbsgc, wddsck, wddscl, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     process observed data set numbers for new uci file

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i4 = 4
   i5 = 5

   !     initialize array of output sites to -999
   DO i = 1, NReach
      OUtsit(i) = -999
   END DO

   !     scan data sets
   DO dsn = 1, MXTS
      !       is this a timeseries dsn
      dstype = wdckdt(WDmsfl, dsn)
      IF (dstype == 1) THEN
         !         it is, count it
         !         get attribute for constituent name
         saind = 289
         salen = 8
         CALL wdbsgc(WDmsfl, dsn, saind, salen, ctmp1, retcod)
         IF (retcod == 0) THEN
            !           put constituent in temp variable
            WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
            IF (ctmp8 == "PREC" .OR. ctmp8 == "EVAP") THEN
               !             found a met data set
               IF (ctmp8 == "PREC") THEN
                  itemp = 1
               ELSE
                  itemp = 2
               END IF
               !             is it observed?
               saind = 288
               salen = 8
               CALL wdbsgc(WDmsfl, dsn, saind, salen, ctmp1, retcod)
               IF (retcod == 0) THEN
                  !               save scenario name
                  WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
                  IF (ctmp8 == "OBSERVED") THEN
                     !                 it is observed, get location
                     saind = 290
                     salen = 8
                     CALL wdbsgc(WDmsfl, dsn, saind, salen, ctmp1, retcod)
                     IF (retcod == 0) THEN
                        !                   save location name
                        WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
                        !                   now look through met segments
                        DO i = 1, NMetsg + NEvap
                           IF (PRcevp(i) == itemp .AND. CMets(i) == ctmp8) THEN
                              !                       this is the one, save it
                              MEtdsn(i) = dsn
                              !                       save the tstype for this data set
                              saind = 1
                              salen = 4
                              CALL wdbsgc(WDmsfl, dsn, saind, salen, ctmp1, retcod)
                              IF (retcod == 0) THEN
                                 CALL carvar(i4, ctmp1, i4, CTstyp(i))
                              ELSE
                                 CTstyp(i) = " "
                              END IF
                           END IF
                        END DO
                     END IF
                  END IF
               END IF
            ELSE IF (ctmp8 == "FLOW") THEN
               !             found a flow data set
               !             get scenario name
               saind = 288
               salen = 8
               CALL wdbsgc(WDmsfl, dsn, saind, salen, ctmp1, retcod)
               IF (retcod == 0) THEN
                  !               save scenario name
                  WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
                  IF (ctmp8 == "OBSERVED") THEN
                     !                 observed flow here, get location
                     saind = 290
                     salen = 8
                     CALL wdbsgc(WDmsfl, dsn, saind, salen, ctmp1, retcod)
                     IF (retcod == 0) THEN
                        !                   save location name
                        WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
                        !                   now look through reach names
                        DO i = 1, NReach
                           !                       this is an output site, save it
                           IF (CRch(i) == ctmp8) OUtsit(i) = dsn
                        END DO
                     END IF
                  END IF
               END IF
            END IF
         END IF
      END IF
   END DO

   !     now fill arrays of dsns for each output site
   !     do we have any output sites?
   outcnt = 0
   NDsnin = 0
   DO i = 1, NReach
      IF (OUtsit(i)/=-999) THEN
         outcnt = outcnt + 1
         !         check to see if these sites can be used for local inflows
         CALL wdatim(WDmsfl, OUtsit(i), strt, stop, tstep, tcode, retcod)
         IF (retcod == 0) THEN
            CALL copyi(i5, SDatim, sdate)
            sdate(6) = 0
            CALL ckdate(strt, sdate, flag)
            IF (flag <= 0) THEN
               !             start of run is after start of data, ok
               CALL copyi(i5, EDatim, edate)
               edate(6) = 0
               CALL ckdate(edate, stop, flag)
               IF (flag <= 0) THEN
                  !               end of run is before end of data, ok
                  NDsnin = NDsnin + 1
                  DSnin(NDsnin) = OUtsit(i)
                  AReain(NDsnin) = UParea(i)
               END IF
            END IF
         END IF
      END IF
   END DO

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(8A1)

END SUBROUTINE ucidsn


SUBROUTINE ucsdsn
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXTS.INC'
   INCLUDE 'CGISIN.INC'
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(8) :: ctmp1
   CHARACTER(8) :: ctmp8
   INTEGER :: dsn, i, i0, j, outcnt, retcod, saind, salen
   EXTERNAL carvar, ckdate, copyi, cvarar, tsdsgn, wdatim, wdbsac, wdbsgc, wddsck, wddscl, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     process simulated data set numbers for new uci file

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0

   !     initialize simulated output dsn array
   CALL zipi(MXRCH * 10, i0, RChdsn)

   outcnt = 0
   DO i = 1, NReach
      IF (OUtsit(i)/=-999) outcnt = outcnt + 1
   END DO
   IF (outcnt > 0) THEN
      !       look for output data sets
      DO dsn = 1, MXTS
         !         get scenario name
         saind = 288
         salen = 8
         CALL wdbsgc(WDmsfl, dsn, saind, salen, ctmp1, retcod)
         IF (retcod == 0) THEN
            !           save scenario name
            WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
            IF (ctmp8 == CScen) THEN
               !             output data set here, get location
               saind = 290
               salen = 8
               CALL wdbsgc(WDmsfl, dsn, saind, salen, ctmp1, retcod)
               IF (retcod == 0) THEN
                  !               save location name
                  WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
                  !               now look through list of output sites
                  DO i = 1, NReach
                     IF (OUtsit(i)/=-999 .AND. CRch(i) == ctmp8) THEN
                        !                   this is an output site, get constituent
                        saind = 289
                        salen = 8
                        CALL wdbsgc(WDmsfl, dsn, saind, salen, ctmp1, retcod)
                        IF (retcod == 0) THEN
                           !                     put constituent in temp variable
                           WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
                           IF (ctmp8 == "FLOW    ") THEN
                              RChdsn(i, 1) = dsn
                           ELSE IF (ctmp8 == "SIMQ    ") THEN
                              RChdsn(i, 2) = dsn
                           ELSE IF (ctmp8 == "SURO    ") THEN
                              RChdsn(i, 3) = dsn
                           ELSE IF (ctmp8 == "IFWO    ") THEN
                              RChdsn(i, 4) = dsn
                           ELSE IF (ctmp8 == "AGWO    ") THEN
                              RChdsn(i, 5) = dsn
                           ELSE IF (ctmp8 == "PETX    ") THEN
                              RChdsn(i, 6) = dsn
                           ELSE IF (ctmp8 == "SAET    ") THEN
                              RChdsn(i, 7) = dsn
                           ELSE IF (ctmp8 == "UZSX    ") THEN
                              RChdsn(i, 8) = dsn
                           ELSE IF (ctmp8 == "LZSX    ") THEN
                              RChdsn(i, 9) = dsn
                           END IF
                        END IF
                     END IF
                  END DO
               END IF
            END IF
         END IF
      END DO
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(8A1)

END SUBROUTINE ucsdsn


SUBROUTINE makdsn(Messfl, Expfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER, INTENT(IN) :: Expfg
   !
   ! Local variable declarations
   !
   INTEGER :: i, i0, j, ncnt, ndsn, nfrec, retcod, saind, salen
   CHARACTER(8) :: ostr
   CHARACTER(1), DIMENSION(8) :: ostr1
   EXTERNAL cvarar, tsdsgn, wdbsac, wddsck, wddscl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     make data sets for new uci file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     EXPFG  - expert system flag

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0

   !     create data sets where we need them
   DO i = 1, NReach
      IF (OUtsit(i)/=-999) THEN
         !         want output here, see if data sets exist
         IF (Expfg == 1) THEN
            !           expert system needs full range of data sets
            ncnt = 9
         ELSE
            !           only need one data set for flow
            ncnt = 1
         END IF
         DO j = 1, ncnt
            IF (RChdsn(i, j) == 0) THEN
               !             need to create data set here
               ndsn = OUtsit(i)
               Loop_3_1: DO
                  ndsn = ndsn + 1
                  CALL wddsck(WDmsfl, ndsn, nfrec, retcod)
                  IF (nfrec <= 0) THEN
                     !             found unused data set
                     CALL wddscl(WDmsfl, OUtsit(i), WDmsfl, ndsn, i0, retcod)
                     IF (retcod == 0) THEN
                        !               successful creation
                        RChdsn(i, j) = ndsn
                        !               put attribute for scenario name
                        saind = 288
                        salen = 8
                        ostr = CScen
                        CALL cvarar(salen, ostr, salen, ostr1)
                        CALL wdbsac(WDmsfl, ndsn, Messfl, saind, salen, ostr1, retcod)
                        !               put next attribute for constituent name
                        saind = 289
                        salen = 8
                        IF (j == 1) THEN
                           ostr = "FLOW    "
                        ELSE IF (j == 2) THEN
                           ostr = "SIMQ    "
                        ELSE IF (j == 3) THEN
                           ostr = "SURO    "
                        ELSE IF (j == 4) THEN
                           ostr = "IFWO    "
                        ELSE IF (j == 5) THEN
                           ostr = "AGWO    "
                        ELSE IF (j == 6) THEN
                           ostr = "PETX    "
                        ELSE IF (j == 7) THEN
                           ostr = "SAET    "
                        ELSE IF (j == 8) THEN
                           ostr = "UZSX    "
                        ELSE IF (j == 9) THEN
                           ostr = "LZSX    "
                        END IF
                        CALL cvarar(salen, ostr, salen, ostr1)
                        CALL wdbsac(WDmsfl, ndsn, Messfl, saind, salen, ostr1, retcod)
                        !               put tstype
                        saind = 1
                        salen = 4
                        CALL cvarar(salen, ostr, salen, ostr1)
                        CALL wdbsac(WDmsfl, ndsn, Messfl, saind, salen, ostr1, retcod)
                        !               put next attribute for location name
                        saind = 290
                        salen = 8
                        ostr = CRch(i)
                        CALL cvarar(salen, ostr, salen, ostr1)
                        CALL wdbsac(WDmsfl, ndsn, Messfl, saind, salen, ostr1, retcod)
                        !               set in time series directory
                        CALL tsdsgn(WDmsfl, ndsn)
                     END IF
                     EXIT Loop_3_1
                  END IF
               END DO Loop_3_1
            END IF
         END DO
      END IF
   END DO

END SUBROUTINE makdsn


SUBROUTINE cuarea
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, k, m, rdn, rup
   EXTERNAL zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     calculate cumulative area upstream of each reach segment

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     initialize variables to zero
   CALL zipr(MXRCH, 0.0, UParea)
   CALL zipr(MXRCH, 0.0, LArea)
   CALL zipr(MXRCH * MXLAND * MXMET, 0.0, UParel)

   !     calculate local and cumulative areas for each reach
   DO j = 1, NReach
      !       do for each reach in original network
      IF (RChmet(j)/=0) THEN
         m = RChmet(j)
      ELSE
         m = 1
      END IF
      DO i = 1, NLandu
         !         sum areas for each land use contributing to each reach
         LArea(j) = LArea(j) + ARealr(i, j)
         UParel(i, j, m) = UParel(i, j, m) + ARealr(i, j)
      END DO
      UParea(j) = UParea(j) + LArea(j)
      rup = j
      i = 1
      Loop_2_1: DO
         !         look through each reach to reach connection
         IF (rup == R2rcon(i, 1)) THEN
            rdn = R2rcon(i, 2)
            !           write(*,*) 'rdn,j',rdn,j
            UParea(rdn) = UParea(rdn) + LArea(j)
            !            WRITE(99,*) 'ADD AREA OF SEGMENT',J,'TO SEGMENT',RDN
            DO k = 1, NLandu
               UParel(k, rdn, m) = UParel(k, rdn, m) + ARealr(k, j)
            END DO
            rup = rdn
            i = 1
         ELSE
            i = i + 1
         END IF
         IF (i > NRconn) EXIT Loop_2_1
      END DO Loop_2_1
      !       been through every reach to reach connection
   END DO

END SUBROUTINE cuarea


SUBROUTINE chkrch(Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CGISIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: chrint, lenstr
   CHARACTER(1), DIMENSION(12) :: crch1
   INTEGER :: i, i12, j
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     see if reaches are numbered sequentially

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     RETCOD - return code 0-ok, 1-not numbered sequentially

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i12 = 12
   Retcod = 0

   DO j = 1, NReach
      CALL cvarar(i12, CRch(j), i12, crch1)
      i = chrint(lenstr(i12, crch1), crch1)
      !         problem, this reach is not numbered sequentially
      IF (i > 0 .AND. i/=j) Retcod = 1
   END DO

END SUBROUTINE chkrch
