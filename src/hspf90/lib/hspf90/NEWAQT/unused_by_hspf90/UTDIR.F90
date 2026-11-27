!

SUBROUTINE tsdrre(Wdmsfl, Datopt, Dostus)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Datopt
   INTEGER, INTENT(IN) :: Dostus
   !
   ! Local variable declarations
   !
   INTEGER :: barcnt, dsfrec, dsn, dstype, i, i0, i6, j, jpos, ldsn, lwdmfl, retcod, saind, salen, &
         & status
   CHARACTER(1), DIMENSION(12) :: ctmp1
   CHARACTER(8) :: ctmp8
   REAL :: rintvl
   CHARACTER(78) :: tbuf78
   INTEGER, EXTERNAL :: wdckdt, zlntxt
   EXTERNAL tsespa, tsespc, wdbsgc, wdbsgi, wid2ud, wtfndt, zipi, zwrscr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     fill in the timeseries directory common block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - wdm data file unit number
   !     DATOPT - look for dates option
   !     DOSTUS - do status bar flag

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i6 = 6

   CTswdm = Wdmsfl
   !     no default base dataset
   CTsbds = 0
   !     nothing found
   CTsdsn = 0
   !     no partial matches allowed
   CParfg = 0

   !     calculate at what intervals to update status bar
   rintvl = float(MXTS) / 40.0
   IF (rintvl < 2.0 .OR. Dostus == 0) THEN
      !       no need to do status bar
      status = 0
   ELSE
      !       do status bar
      status = 1
   END IF
   barcnt = 0
   jpos = 15

   DO dsn = 1, MXTS

      IF (status == 1) THEN
         !         update status bar
         barcnt = barcnt + 1
         IF (barcnt > int(rintvl)) THEN
            !           add to status bar this time
            tbuf78 = "."
            i = 14
            jpos = jpos + 1
            CALL zwrscr(tbuf78(1:1), i, jpos)
            barcnt = 0
         END IF
      END IF

      !       initialize portion of common
      CTssav(dsn) = i0
      !       assume no dataset
      CTsava(dsn) = -1
      CTsgps(dsn) = i0
      CTsts(dsn) = i0
      CTstu(dsn) = i0
      !       set not selected
      CTssel(dsn) = 0
      CALL zipi(i6, i0, CTssdt(1, dsn))
      CALL zipi(i6, i0, CTsedt(1, dsn))
      CTssen(dsn) = " "
      CTsloc(dsn) = " "
      CTscon(dsn) = " "
      !       adjust wdm and dsn as needed
      CALL wid2ud(Wdmsfl, dsn, lwdmfl, ldsn)
      !       is this a timeseries dsn
      dstype = wdckdt(lwdmfl, ldsn)
      IF (dstype == 1) THEN
         !         it is, count it
         CTsdsn = CTsdsn + 1
         !         set label available
         CTsava(dsn) = 0
         !         get time step
         salen = 1
         saind = 33
         CALL wdbsgi(Wdmsfl, dsn, saind, salen, CTsts(dsn), retcod)
         !           set time step to default of 1
         IF (retcod/=i0) CTsts(dsn) = 1
         !         get time units
         saind = 17
         CALL wdbsgi(Wdmsfl, dsn, saind, salen, CTstu(dsn), retcod)
         !           set to default of daily time units
         IF (retcod/=i0) CTstu(dsn) = 4
         !         group pointer size
         saind = 34
         CALL wdbsgi(Wdmsfl, dsn, saind, salen, CTsgps(dsn), retcod)
         !           could not get group size, set to default
         IF (retcod/=i0) CTsgps(dsn) = 6

         !         get data-set scenario name
         saind = 288
         salen = 8
         CALL wdbsgc(Wdmsfl, dsn, saind, salen, ctmp1, retcod)
         IF (retcod == i0) THEN
            !           save scenario name
            WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
            CTssen(dsn) = ctmp8
         END IF

         !         get data-set reach name
         saind = 290
         salen = 8
         CALL wdbsgc(Wdmsfl, dsn, saind, salen, ctmp1, retcod)
         IF (retcod == i0) THEN
            !           save reach name
            WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
            CTsloc(dsn) = ctmp8
         END IF

         !         get next attribute for constituent name
         saind = 289
         salen = 8
         CALL wdbsgc(Wdmsfl, dsn, saind, salen, ctmp1, retcod)
         IF (retcod == -107 .AND. CTsloc(dsn)/="        ") THEN
            !           this attribute not present but location name is,
            !           try tstype for constituent
            saind = 1
            salen = 4
            CALL wdbsgc(Wdmsfl, dsn, saind, salen, ctmp1, retcod)
            ctmp1(5) = " "
            ctmp1(6) = " "
            ctmp1(7) = " "
            ctmp1(8) = " "
         END IF
         IF (retcod == i0) THEN
            !           put constituent in temp variable
            WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
            CTscon(dsn) = ctmp8
         END IF

         IF (zlntxt(CTssen(dsn)) == 0) CTssen(dsn) = "<unk>"
         IF (zlntxt(CTsloc(dsn)) == 0) CTsloc(dsn) = "<unk>"
         IF (zlntxt(CTscon(dsn)) == 0) CTscon(dsn) = "<unk>"
         !         always valid scenario, location, constituent names --> valid label
         CTsava(dsn) = 1

         !         IF (ZLNTXT(CTSSEN(DSN)).GT.0 .AND.
         !    $        ZLNTXT(CTSLOC(DSN)).GT.0 .AND.
         !    $        ZLNTXT(CTSCON(DSN)).GT.0) THEN
         !           valid scenario, location, constituent names --> valid label
         !           CTSAVA(DSN) = 1
         !         END IF

         IF (Datopt == 1) THEN
            !           get start and end dates for each data set
            j = 1
            CALL wtfndt(Wdmsfl, dsn, j, dsfrec, CTssdt(1, dsn), CTsedt(1, dsn), retcod)
            IF (CTssdt(1, dsn) > i0) THEN
               !             data available
               CTsava(dsn) = 3
            ELSE
               !             data checked but not available
               CTsava(dsn) = 2
            END IF
         END IF
      END IF
   END DO

   WRITE(99, *) "found ", CTsdsn, " datasets"
   !     initialize specs to undefined
   ctmp8 = "        "
   CALL tsespc(ctmp8, ctmp8, ctmp8)
   CALL tsespa(i0)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(8A1)

END SUBROUTINE tsdrre


SUBROUTINE tsebse(Tsbds)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Tsbds
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set base dataset number

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TSBDS  - wdm data file base dataset (has generic specs)

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   CTsbds = Tsbds

END SUBROUTINE tsebse


SUBROUTINE tsdspc(Dsn, Lscenm, Lrchnm, Lconnm, Tu, Ts, Sdate, Edate, Grpsiz)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Dsn
   CHARACTER(8), INTENT(OUT) :: Lscenm
   CHARACTER(8), INTENT(OUT) :: Lrchnm
   CHARACTER(8), INTENT(OUT) :: Lconnm
   INTEGER, INTENT(OUT) :: Tu
   INTEGER, INTENT(OUT) :: Ts
   INTEGER, INTENT(OUT), DIMENSION(6) :: Sdate
   INTEGER, INTENT(OUT), DIMENSION(6) :: Edate
   INTEGER, INTENT(OUT) :: Grpsiz
   !
   ! Local variable declarations
   !
   INTEGER :: dsfrec, i, ldsn, lwdmfl, retcod
   EXTERNAL wid2ud, wtfndt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     find info about a dataset from in memory buffer

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSN    - Dataset number containing data to find out about
   !     LSCENM - Name of scenario associated with DSN
   !     LRCHNM - Name of reach associated with DSN
   !     LCONNM - Name of constituent associated with DSN
   !     TU     - Default timeunits
   !     TS     - Default timestep
   !     SDATE  - Data start date
   !     EDATE  - Data end date
   !     GRPSIZ - Group pointer size

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     init output arguments
   Lscenm = " "
   Lrchnm = " "
   Lconnm = " "
   Tu = 0
   Ts = 0
   Grpsiz = 0
   DO i = 1, 6
      Sdate(i) = 0
      Edate(i) = 0
   END DO

   IF (Dsn <= MXTS) THEN
      !       dsn in range
      IF (CTsava(Dsn) > 0) THEN
         !         valid label exists
         Lscenm = CTssen(Dsn)
         Lrchnm = CTsloc(Dsn)
         Lconnm = CTscon(Dsn)
         Tu = CTstu(Dsn)
         Ts = CTsts(Dsn)
         Grpsiz = CTsgps(Dsn)
         !         adjust wdm and dsn as needed
         CALL wid2ud(CTswdm, Dsn, lwdmfl, ldsn)
         !         need to determine what data is available
         i = 1
         CALL wtfndt(lwdmfl, ldsn, i, dsfrec, CTssdt(1, Dsn), CTsedt(1, Dsn), retcod)
         IF (CTssdt(1, Dsn) > 0) THEN
            !           data available
            CTsava(Dsn) = 3
         ELSE
            !           data checked but not available
            CTsava(Dsn) = 2
         END IF
         DO i = 1, 6
            Sdate(i) = CTssdt(i, Dsn)
            Edate(i) = CTsedt(i, Dsn)
         END DO
      END IF
   END IF

END SUBROUTINE tsdspc


SUBROUTINE tsespc(Spsen, Sploc, Spcon)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(IN) :: Spsen
   CHARACTER(8), INTENT(IN) :: Sploc
   CHARACTER(8), INTENT(IN) :: Spcon
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set sen,loc,con specs for matching

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SPSEN  - Specified scenario (blanks if all)
   !     SPLOC  - Specified location (blanks if all)
   !     SPCON  - Specified constituent (blanks if all)

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   CSpsen = Spsen
   CSploc = Sploc
   CSpcon = Spcon

END SUBROUTINE tsespc


SUBROUTINE tsespa(Spava)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Spava
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set available specs for matching

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SPAVA  - Specified availability (0 if all)

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   CSpava = Spava

END SUBROUTINE tsespa


SUBROUTINE tsparf(Parfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Parfg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set partial flag for matching

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PARFG  - partial matching flag,
   !              0 - no partial matching of specs
   !              1 - partial matching allowed

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   CParfg = Parfg

END SUBROUTINE tsparf


SUBROUTINE tsdsm(Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Dsn
   !
   ! Local variable declarations
   !
   INTEGER :: clen, donfg, llen, slen
   CHARACTER(8) :: lctsco, lctslo, lctsse
   INTEGER, EXTERNAL :: zlntxt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     find next matching dataset from in memory buffer

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSN    - input base dataset, output matching dataset, 0 if none

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   donfg = 0
   IF (Dsn < 1) THEN
      Dsn = 1
   ELSE IF (Dsn > MXTS) THEN
      Dsn = MXTS
   END IF
   slen = zlntxt(CSpsen)
   llen = zlntxt(CSploc)
   clen = zlntxt(CSpcon)
   Loop_1_1: DO
      IF (CTsava(Dsn) > 0) THEN
         !         valid dataset here, does it meet specs, assume it does
         donfg = 1
         IF (slen > 0) THEN
            !           scenario spec to check against
            IF (CParfg == 1) THEN
               !             allow partial match, use only length of spec
               lctsse = CTssen(Dsn)(1:slen)
            ELSE
               !             no partial matches allowed, use full length
               lctsse = CTssen(Dsn)
            END IF
            !             fails scenario
            IF (CSpsen/=lctsse) donfg = 0
         END IF
         IF (llen > 0 .AND. donfg == 1) THEN
            !           location spec to check against
            IF (CParfg == 1) THEN
               !             allow partial match, use only length of spec
               lctslo = CTsloc(Dsn)(1:llen)
            ELSE
               !             no partial matches allowed, use full length
               lctslo = CTsloc(Dsn)
            END IF
            !             fails location
            IF (CSploc/=lctslo) donfg = 0
         END IF
         IF (clen > 0 .AND. donfg == 1) THEN
            !           constituent spec to check against
            IF (CParfg == 1) THEN
               !             allow partial match, use only length of spec
               lctsco = CTscon(Dsn)(1:clen)
            ELSE
               !             no partial matches allowed, use full length
               lctsco = CTscon(Dsn)
            END IF
            !             fails constituent
            IF (CSpcon/=lctsco) donfg = 0
         END IF
         IF (CSpava/=0 .AND. CSpava/=CTsava(Dsn)) donfg = 0
      END IF

      IF (donfg == 0) THEN
         !         not this one
         IF (Dsn < MXTS) THEN
            !           try the next one
            Dsn = Dsn + 1
         ELSE
            !           no match
            Dsn = 0
            donfg = 1
         END IF
      END IF
      IF (donfg/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE tsdsm


SUBROUTINE tsdsma(Basdsn, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Basdsn
   INTEGER, INTENT(INOUT) :: Dsn
   !
   ! Local variable declarations
   !
   INTEGER :: ldsn
   EXTERNAL tsdsm
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     find next matching dataset from in memory buffer, add if needed

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     BASDSN - input base dataset
   !     DSN    - new data set number

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   Dsn = Basdsn
   !       start looking with first dsn
   IF (Dsn <= 0) Dsn = 1
   ldsn = Dsn
   CALL tsdsm(ldsn)
   IF (ldsn == 0) THEN
      Loop_1_1: DO
         !       nothing matches, need to add
         IF (CTsava(Dsn) == -1) THEN
            !           a free spot, reserve it
            CTsava(Dsn) = -Basdsn
            !           mark it for saving
            CTssav(Dsn) = 1
            ldsn = Dsn
         ELSE IF (Dsn < MXTS) THEN
            !           try next spot
            Dsn = Dsn + 1
         ELSE
            !           it will not work
            ldsn = -1
         END IF
         !         loop back if needed
         IF (ldsn/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   IF (ldsn > 0) THEN
      !       have a match
      Dsn = ldsn
   ELSE
      !       no match and no space
      Dsn = 0
   END IF

END SUBROUTINE tsdsma


SUBROUTINE tsdsmd
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Local variable declarations
   !
   INTEGER :: ldsn
   EXTERNAL tsdsm
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     find matching datasets from in memory buffer, flag to delete

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   ldsn = 1
   Loop_1_1: DO
      CALL tsdsm(ldsn)
      IF (ldsn > 0) THEN
         !         a match, flag to delete
         CTssav(ldsn) = -1
         !         keep looking
         ldsn = ldsn + 1
      END IF
      IF (ldsn == 0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE tsdsmd


SUBROUTINE tsdscl(Messfl, Adfg, Dlfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER, INTENT(IN) :: Adfg
   INTEGER, INTENT(IN) :: Dlfg
   !
   ! Local variable declarations
   !
   INTEGER :: basdsn, bdsn, bwdm, dsn, i0, ndsn, ntype, nwdm, retcod, saind, salen
   CHARACTER(1), DIMENSION(12) :: ctmp1
   CHARACTER(12) :: ctmp12
   CHARACTER(8) :: ctmp8
   EXTERNAL wdbsac, wddscl, wddsdl, wid2ud
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     clear out pending dataset adds and deletes from in memory buffer

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL  - message file unit number
   !     ADFG    - add clear out flag
   !     DLFG    - delete clear out flag

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(ctmp1, ctmp8), (ctmp1, ctmp12)

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   ctmp12 = " "
   DO dsn = 1, MXTS
      IF (Dlfg/=0 .AND. CTssav(dsn) == -1) THEN
         !         delete dataset
         CALL wid2ud(i0, dsn, nwdm, ndsn)
         CALL wddsdl(nwdm, ndsn, retcod)
         WRITE(99, *) "deleted:", dsn, retcod
         CTssav(dsn) = 0
         CTsava(dsn) = -1
         CTssel(dsn) = 0
      ELSE IF (Adfg/=0 .AND. CTssav(dsn) == 1) THEN
         !         add dsn
         ntype = 0
         basdsn = abs(CTsava(dsn))
         CALL wid2ud(i0, basdsn, bwdm, bdsn)
         CALL wid2ud(i0, dsn, nwdm, ndsn)
         CALL wddscl(bwdm, bdsn, nwdm, ndsn, ntype, retcod)
         WRITE(99, *) "added  :", basdsn, dsn, retcod
         IF (retcod == 0) THEN
            !           put data-set scenario name
            ctmp8 = CTssen(dsn)
            saind = 288
            salen = 8
            CALL wdbsac(CTswdm, dsn, Messfl, saind, salen, ctmp1, retcod)
            !           add complete
            CTssav(dsn) = 0
            CTsava(dsn) = 1
         END IF
      END IF
   END DO

END SUBROUTINE tsdscl


SUBROUTINE tsdsvl(Wdmsfl, Mxloc, Dostus, Ucipth, Nloc, Lat, Lng, Mkstat, Lcid, Lcname, Clocid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxloc
   INTEGER :: Wdmsfl
   INTEGER, INTENT(IN) :: Dostus
   CHARACTER(64) :: Ucipth
   INTEGER, INTENT(OUT) :: Nloc
   REAL, INTENT(INOUT), DIMENSION(Mxloc) :: Lat
   REAL, DIMENSION(Mxloc) :: Lng
   INTEGER, INTENT(OUT), DIMENSION(Mxloc) :: Mkstat
   INTEGER, INTENT(OUT), DIMENSION(Mxloc) :: Lcid
   CHARACTER(40), INTENT(INOUT), DIMENSION(Mxloc) :: Lcname
   CHARACTER(8), INTENT(OUT), DIMENSION(Mxloc) :: Clocid
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(8, MXTS) :: ctsna1
   CHARACTER(8), DIMENSION(MXTS) :: ctsnam
   CHARACTER(1), DIMENSION(4), SAVE :: cuci
   CHARACTER(8) :: curnam
   CHARACTER(1), DIMENSION(64) :: filnam
   INTEGER :: flen, found, i, i0, i1, i4, i64, i8, ilen, intvl1, intvl2, ipos, j, k, namfnd, &
         & npass, numnam, pthlen, remlen, retcod, saind, salen, senlen, spos, status
   CHARACTER(8), DIMENSION(3) :: gloid
   LOGICAL :: iexist
   INTEGER, DIMENSION(MXTS) :: ival
   CHARACTER(1), DIMENSION(48) :: lcnam1
   REAL :: rintvl
   CHARACTER(1), DIMENSION(8 * MXTS) :: strin1
   CHARACTER(78) :: tbuf78
   CHARACTER(40) :: tmpnam
   CHARACTER(64) :: ucinam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL asrtc, carvar, chrchr, cvarar, gstglv, wdbsgc, wdbsgr, zipi, zwrscr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set global valid values for scenario, location, and constituent
   !     and save information for maps and scenario functions

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - wdm file unit number
   !     MXLOC  - maximum possible locations to map
   !     NLOC   - number of locations to map
   !     MKSTAT - status of each marker location
   !     UCIPTH - path to uci files for this basin
   !     LAT    - lat of each location
   !     LNG    - long of each location
   !     LCID   - id numbers of each location
   !     LCNAME - name of each location
   !     CLOCID - short name of each location
   !     DOSTUS - do status bar flag

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCE + + +
   EQUIVALENCE(ctsnam, ctsna1)

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cuci/".", "u", "c", "i"/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4
   i8 = 8
   i64 = 64

   rintvl = float(MXTS) / 40.0
   IF (rintvl < 2.0 .OR. Dostus == 0) THEN
      !       no need to do status bar
      status = 0
   ELSE
      !       do status bar
      status = 1
   END IF
   spos = 54

   gloid(1) = "SCENARIO"
   gloid(2) = "LOCATION"
   gloid(3) = "CONSTITU"

   DO npass = 1, 3
      !       make three passes, once for scen, loc, and const

      IF (status == 1) THEN
         !         update status bar
         tbuf78 = "."
         i = 14
         spos = spos + 1
         CALL zwrscr(tbuf78(1:1), i, spos)
      END IF
      !       first look through array of names to build list
      numnam = 0
      DO i = 1, MXTS
         IF (npass == 1) THEN
            curnam = CTssen(i)
         ELSE IF (npass == 2) THEN
            curnam = CTsloc(i)
         ELSE
            curnam = CTscon(i)
         END IF
         IF (curnam/="        ") THEN
            !           may want to add to list
            found = 0
            IF (numnam > 0) THEN
               !             already there?
               k = 0
               Loop_3_1: DO
                  k = k + 1
                  !                 dont need to add
                  IF (ctsnam(k) == curnam) found = 1
                  IF (found/=0 .OR. k >= numnam) EXIT Loop_3_1
               END DO Loop_3_1
            END IF
            IF (found == 0) THEN
               !             add a new name
               numnam = numnam + 1
               ctsnam(numnam) = curnam
               !               dummy for loc
               IF (npass == 2) Lat(numnam) = -999.0
            END IF
         END IF
      END DO

      !       sort names in place
      CALL asrtc(i1, i8, numnam, ctsna1, ival)
      IF (status == 1) THEN
         !         update status bar
         tbuf78 = "."
         i = 14
         spos = spos + 1
         CALL zwrscr(tbuf78(1:1), i, spos)
      END IF
      IF (npass == 2) THEN
         !         save additional info for locations
         Nloc = numnam
         DO i = 1, numnam
            !           set flag to indicate long name not yet found
            namfnd = 0
            !           return additional info for locations, short name
            Clocid(i) = ctsnam(i)
            !           location handle
            Lcid(i) = i
            !           assume all location selected <TEMP>
            Mkstat(i) = i1
            DO k = 1, MXTS
               !             look for all dsns at this location
               IF (ctsnam(i) == CTsloc(k)) THEN
                  !               save integer location name
                  CTsilc(k) = i
                  IF (Lat(i) < -100.0) THEN
                     !                 get attribute for location lat
                     saind = 8
                     salen = 1
                     CALL wdbsgr(Wdmsfl, k, saind, salen, Lat(i), retcod)
                     !                 get attribute for location lng
                     saind = 9
                     CALL wdbsgr(Wdmsfl, k, saind, salen, Lng(i), retcod)
                  END IF
                  !               get attribute for station name
                  saind = 45
                  salen = 48
                  CALL wdbsgc(Wdmsfl, k, saind, salen, lcnam1, retcod)
                  ilen = 40
                  CALL carvar(ilen, lcnam1, ilen, tmpnam)
                  IF (namfnd == 0) THEN
                     !                 use this name as location name
                     Lcname(i) = tmpnam
                     namfnd = 1
                  ELSE IF (namfnd == 1 .AND. Lcname(i)/=tmpnam) THEN
                     !                 already found a name for this location and not the same
                     Lcname(i) = " "
                  END IF
               END IF
            END DO
            intvl1 = int(numnam * 0.33)
            intvl2 = int(numnam * 0.67)
            IF (status == 1 .AND. (i == intvl1 .OR. i == intvl2)) THEN
               !             update status bar
               tbuf78 = "."
               j = 14
               spos = spos + 1
               CALL zwrscr(tbuf78(1:1), j, spos)
            END IF
         END DO
      END IF

      IF (npass/=1) THEN
         !         location or constit loop, blank out associated attribute
         CALL zipi(numnam, i0, ival)
      ELSE
         !         scenario loop, check for uci files
         DO i = 1, numnam
            !           build uci file name from path name and scenario name
            senlen = zlntxt(ctsnam(i))
            remlen = i64 - zlntxt(Ucipth)
            pthlen = zlntxt(Ucipth)
            !             put path with file name
            IF (pthlen > 0) CALL cvarar(pthlen, Ucipth, pthlen, filnam(1))
            CALL cvarar(senlen, ctsnam(i), remlen, filnam(zlntxt(Ucipth) + 1))
            CALL chrchr(i4, cuci, filnam(zlntxt(Ucipth) + senlen + 1))
            CALL carvar(i64, filnam, i64, ucinam)
            !           see if uci file exists
            INQUIRE(FILE=ucinam, EXIST=iexist)
            IF (iexist) THEN
               !             yes, file does exist
               ival(i) = 1
            ELSE
               !             no, file does not exist
               ival(i) = 0
            END IF
         END DO
      END IF

      !       now put those names into global valid values
      ipos = 1
      DO i = 1, numnam
         !         put valid responses into global valid array
         CALL cvarar(i8, ctsnam(i), i8, strin1(ipos))
         ipos = ipos + 8
      END DO
      flen = 8
      ilen = 8 * numnam
      CALL gstglv(gloid(npass), flen, ilen, strin1, numnam, ival)

      !       save count and name info in common block
      IF (npass == 1) THEN
         CNtsen = numnam
         DO i = 1, numnam
            UNisen(i) = ctsnam(i)
         END DO
      ELSE IF (npass == 2) THEN
         CNtloc = numnam
         DO i = 1, numnam
            UNiloc(i) = ctsnam(i)
         END DO
      ELSE
         CNtcon = numnam
         DO i = 1, numnam
            UNicon(i) = ctsnam(i)
         END DO
      END IF
   END DO

END SUBROUTINE tsdsvl


SUBROUTINE tsiden(Locid, Nmatch, Connam, Scennm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(8) :: Locid
   INTEGER, INTENT(INOUT) :: Nmatch
   CHARACTER(8), INTENT(OUT), DIMENSION(10) :: Connam
   CHARACTER(8), INTENT(OUT), DIMENSION(10) :: Scennm
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: cblank
   INTEGER :: dsn, retcod
   EXTERNAL tsdsm, tsespc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     identify scenarios and constituents associated with a selected
   !     location for the map identification screen

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NMATCH - number of constituent, scenario pairs found
   !     LOCID  - short location name for which to find matches
   !     CONNAM - matching constituent names
   !     SCENNM - matching scenario names

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   cblank = "        "
   CALL tsespc(cblank, Locid, cblank)
   dsn = 0
   Nmatch = 0
   retcod = 0
   Loop_1_1: DO

      dsn = dsn + 1
      CALL tsdsm(dsn)
      IF (dsn > 0) THEN
         !         get scenario and constituent
         Nmatch = Nmatch + 1
         Scennm(Nmatch) = CTssen(dsn)
         Connam(Nmatch) = CTscon(dsn)
      ELSE
         !         cant find specified scen,loc,cons dsn
         retcod = -1
      END IF
      IF (retcod/=0 .OR. Nmatch >= 10) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE tsiden


SUBROUTINE tsretn(Dsn, Csen, Cloc, Ccon)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsn
   CHARACTER(8), INTENT(OUT) :: Csen
   CHARACTER(8), INTENT(OUT) :: Cloc
   CHARACTER(8), INTENT(OUT) :: Ccon
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     identify scenarios, locations, and constituents associated
   !     with a selected data set number

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSN    - data set number
   !     CSEN   - scenario name
   !     CLOC   - location name
   !     CCON   - constituent name

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Csen = CTssen(Dsn)
   Cloc = CTsloc(Dsn)
   Ccon = CTscon(Dsn)

END SUBROUTINE tsretn


SUBROUTINE tsaput(Dsn, Csen, Cloc, Ccon)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsn
   CHARACTER(8), INTENT(IN) :: Csen
   CHARACTER(8), INTENT(IN) :: Cloc
   CHARACTER(8), INTENT(IN) :: Ccon
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put scenarios, locations, and constituent attributes
   !     for a selected data set number

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSN    - data set number
   !     CSEN   - scenario name
   !     CLOC   - location name
   !     CCON   - constituent name

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   CTssen(Dsn) = Csen
   CTsloc(Dsn) = Cloc
   CTscon(Dsn) = Ccon

   IF (Csen == "        " .OR. Cloc == "        " .OR. Ccon == "        ") CTsava(Dsn) = 0

END SUBROUTINE tsaput


SUBROUTINE tsdsac(Dsn, Actflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT) :: Actflg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     returns whether a dataset is active or not

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSN    - dataset number
   !     ACTFLG - active flag - 1:yes, 0:no

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Dsn > 0 .AND. Dsn < MXTS) THEN
      Actflg = CTssel(Dsn)
   ELSE
      Actflg = 0
   END IF

END SUBROUTINE tsdsac


SUBROUTINE tsdsas(Dsn, Actflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Actflg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     sets whether a dataset is active or not

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSN    - dataset number
   !     ACTFLG - active flag - 1:yes, 0:no

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Dsn > 0 .AND. Dsn < MXTS) CTssel(Dsn) = Actflg

END SUBROUTINE tsdsas


SUBROUTINE tsdslc(Dsn, Locid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT) :: Locid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     returns location of a dataset

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSN    - dataset number
   !     LOCID  - location id

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Locid = CTsilc(Dsn)

END SUBROUTINE tsdslc


SUBROUTINE gtadsn(Mxdsn, Ndsn, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXTS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxdsn
   INTEGER, INTENT(INOUT) :: Ndsn
   INTEGER, INTENT(INOUT), DIMENSION(Mxdsn) :: Dsn
   !
   ! Local variable declarations
   !
   INTEGER :: clid, i, itmp, j, ldsn
   EXTERNAL clactq, gtcdsn, tsdsac
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     return all active selected datasets

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MXDSN   - max number of datasets to return
   !     NDSN    - number of datasets
   !     DSN     - array of dataset numbers

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     assume no active and selected datasets
   Ndsn = 0

   !     start at first class
   clid = 1
   Loop_1_3: DO
      !       look for active classes
      CALL clactq(clid)
      IF (clid > 0) THEN
         !         class is active, anything selected
         j = 0
         Loop_2_2: DO
            j = j + 1
            !           get the data set number for the jth element of this class
            CALL gtcdsn(j, clid, ldsn)
            CALL tsdsac(ldsn, itmp)
            IF (itmp > 0) THEN
               !             need this one
               i = Ndsn
               IF (Ndsn > 0) THEN
                  Loop_3_1: DO
                     !               do we already have it?
                     IF (Dsn(i) == ldsn) THEN
                        !                   already have it
                        i = -1
                     ELSE
                        !                   try next one
                        i = i - 1
                     END IF
                     IF (i <= 0) EXIT Loop_3_1
                  END DO Loop_3_1
               END IF

               IF (i == 0) THEN
                  !               need it
                  Ndsn = Ndsn + 1
                  Dsn(Ndsn) = ldsn
               END IF
            END IF
            IF (Ndsn >= Mxdsn .OR. j >= MXTS) THEN
               clid = clid + 1
               EXIT Loop_2_2
            END IF
         END DO Loop_2_2
      END IF
      IF (clid == 0 .OR. Ndsn >= Mxdsn) EXIT Loop_1_3
   END DO Loop_1_3

END SUBROUTINE gtadsn


SUBROUTINE tsdssc(Old, Dsn, Sennam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Old
   INTEGER, INTENT(IN) :: Dsn
   CHARACTER(8), INTENT(IN) :: Sennam
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     sets the scenario loc const names for a data set in the directory,
   !     used after creating a new scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OLD    - old dataset number copied from
   !     DSN    - new dataset number
   !     SENNAM - scenario name

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Dsn > 0 .AND. Dsn < MXTS) THEN
      CTssen(Dsn) = Sennam
      CTsloc(Dsn) = CTsloc(Old)
      CTscon(Dsn) = CTscon(Old)
      CTsilc(Dsn) = CTsilc(Old)
      CTstu(Dsn) = CTstu(Old)
      CTsts(Dsn) = CTsts(Old)
      CTsava(Dsn) = -1 * Old
   END IF

END SUBROUTINE tsdssc


SUBROUTINE tsdsgn(Wdmsfl, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(12) :: ctmp1
   CHARACTER(8) :: ctmp8
   INTEGER :: dsfrec, i0, j, ldsn, lwdmfl, retcod, saind, salen
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL wdbsgc, wdbsgi, wid2ud, wtfndt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     sets the scenario loc const names for a data set in the directory,
   !     used after generating a new data set

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSN    - new dataset number
   !     WDMSFL - wdm data file unit number

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   IF (Dsn > 0 .AND. Dsn < MXTS) THEN
      !       okay data set number to add
      !       set label available
      CTsava(Dsn) = 0
      !       get time step
      salen = 1
      saind = 33
      CALL wdbsgi(Wdmsfl, Dsn, saind, salen, CTsts(Dsn), retcod)
      !         set time step to default of 1
      IF (retcod/=i0) CTsts(Dsn) = 1
      !       get time units
      saind = 17
      CALL wdbsgi(Wdmsfl, Dsn, saind, salen, CTstu(Dsn), retcod)
      !         set to default of daily time units
      IF (retcod/=i0) CTstu(Dsn) = 4
      !       group pointer size
      saind = 34
      CALL wdbsgi(Wdmsfl, Dsn, saind, salen, CTsgps(Dsn), retcod)
      !         could not get group size, set to default
      IF (retcod/=i0) CTsgps(Dsn) = 6

      !       get data-set scenario name
      saind = 288
      salen = 8
      CALL wdbsgc(Wdmsfl, Dsn, saind, salen, ctmp1, retcod)
      IF (retcod == i0) THEN
         !         save scenario name
         WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
         CTssen(Dsn) = ctmp8
      END IF

      !       get data-set reach name
      saind = 290
      salen = 8
      CALL wdbsgc(Wdmsfl, Dsn, saind, salen, ctmp1, retcod)
      IF (retcod == i0) THEN
         !         save reach name
         WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
         CTsloc(Dsn) = ctmp8
      END IF

      !       get next attribute for constituent name
      saind = 289
      salen = 8
      CALL wdbsgc(Wdmsfl, Dsn, saind, salen, ctmp1, retcod)
      IF (retcod == -107 .AND. CTsloc(Dsn)/="        ") THEN
         !         this attribute not present but location name is,
         !         try tstype for constituent
         saind = 1
         salen = 4
         CALL wdbsgc(Wdmsfl, Dsn, saind, salen, ctmp1, retcod)
         ctmp1(5) = " "
         ctmp1(6) = " "
         ctmp1(7) = " "
         ctmp1(8) = " "
      END IF
      IF (retcod == i0) THEN
         !         put constituent in temp variable
         WRITE(ctmp8, 99001)(ctmp1(j), j = 1, 8)
         CTscon(Dsn) = ctmp8
      END IF

      !         valid scenario, location, constituent names --> valid label
      IF (zlntxt(CTssen(Dsn)) > 0 .AND. zlntxt(CTsloc(Dsn)) > 0 .AND. zlntxt(CTscon(Dsn)) > 0) THEN
         CTsava(Dsn) = 1
      END IF

      !       adjust wdm and dsn as needed
      CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)
      !       get start and end dates for each data set
      j = 1
      CALL wtfndt(lwdmfl, ldsn, j, dsfrec, CTssdt(1, Dsn), CTsedt(1, Dsn), retcod)
      IF (CTssdt(1, Dsn) > i0) THEN
         !         data available
         CTsava(Dsn) = 3
         CTsdsn = CTsdsn + 1
      ELSE
         !         data checked but not available
         CTsava(Dsn) = 2
      END IF
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(8A1)

END SUBROUTINE tsdsgn


SUBROUTINE tsdsav(Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Dsn
   !
   ! Local variable declarations
   !
   INTEGER :: donfg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     find next available dataset from in memory buffer

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSN    - input base dataset, output next avail dataset, 0 if none

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   donfg = 0
   Dsn = Dsn + 1
   IF (Dsn < 1) THEN
      Dsn = 1
   ELSE IF (Dsn > MXTS) THEN
      Dsn = MXTS
   END IF
   Loop_1_1: DO
      IF (CTsava(Dsn) == -1) THEN
         !         available dataset here
         donfg = 1
         !         not this one
      ELSE IF (Dsn < MXTS) THEN
         !           try the next one
         Dsn = Dsn + 1
      ELSE
         !           none available
         Dsn = 0
         donfg = 1
      END IF
      IF (donfg/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE tsdsav


SUBROUTINE tsdsex(Dsn, Exflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(OUT) :: Exflg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     returns whether a dataset exists or not

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSN    - dataset number
   !     EXFLG  - exists flag - <=0:no, >0:yes

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Dsn > 0 .AND. Dsn < MXTS) THEN
      Exflg = CTsava(Dsn)
   ELSE
      Exflg = 0
   END IF

END SUBROUTINE tsdsex


SUBROUTINE tsdsct(Lntloc, Lntsen, Lntcon, Lntdsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Lntloc
   INTEGER, INTENT(OUT) :: Lntsen
   INTEGER, INTENT(OUT) :: Lntcon
   INTEGER, INTENT(OUT) :: Lntdsn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     returns count of unique locs, scenarios and constits

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LNTLOC - count of unique locations
   !     LNTSEN - count of scenarios
   !     LNTCON - count of constituents
   !     LNTDSN - count of datasets

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Lntloc = CNtloc
   Lntsen = CNtsen
   Lntcon = CNtcon
   Lntdsn = CTsdsn

END SUBROUTINE tsdsct


SUBROUTINE tsdsun(Lunloc, Lunsen, Luncon)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSDIR.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(OUT), DIMENSION(*) :: Lunloc
   CHARACTER(8), INTENT(OUT), DIMENSION(*) :: Lunsen
   CHARACTER(8), INTENT(OUT), DIMENSION(*) :: Luncon
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     returns unique locs, scenarios and constits

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LUNLOC - unique locations
   !     LUNSEN - scenarios
   !     LUNCON - constituents

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, CNtloc
      Lunloc(i) = UNiloc(i)
   END DO
   DO i = 1, CNtsen
      Lunsen(i) = UNisen(i)
   END DO
   DO i = 1, CNtcon
      Luncon(i) = UNicon(i)
   END DO

END SUBROUTINE tsdsun
