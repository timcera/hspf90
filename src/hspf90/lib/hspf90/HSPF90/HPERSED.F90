SUBROUTINE psedmt
   USE hspf_crintp_storage, ONLY: &
         outlev => crinv2_outlev
   USE hspf_scratch_cplse, ONLY: &
         affix, &
         cover, &
         coverm, &
         crvfg, &
         csnofg, &
         delt, &
         delt60, &
         dets, &
         drydfg, &
         jger, &
         jrer, &
         jser, &
         kger, &
         krer, &
         kser, &
         messu, &
         ncanpy, &
         nvsi, &
         nvsim, &
         pwatfg, &
         sdif, &
         sdopfg, &
         sedpm1, &
         smpf, &
         stcap, &
         surs, &
         uunits, &
         vsivfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the input for section sedmnt

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SEDMNT1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i2, i4, j
   REAL, DIMENSION(6) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   !     initialize variables not set in SDRST
   DO j = 1, 5
      SDif(j) = 0.0
   END DO

   IF (OUtlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION SEDMNT")
   END IF

   DRydfg = 1

   !     process values in table-type sed-parm1
   i2 = 41
   i4 = 3
   CALL itable(i2, i1, i4, UUnits, SEdpm1)

   !     process values in table-type sed-parm2
   i2 = 42
   i4 = 6
   CALL rtable(i2, i1, i4, UUnits, rval)

   SMpf = rval(1)
   KRer = rval(2)
   JRer = rval(3)
   AFfix = rval(4)
   COver = rval(5)
   NVsi = rval(6) * DElt / 1440.0

   !     process values in table-type sed-parm3
   i2 = 43
   i4 = 4
   CALL rtable(i2, i1, i4, UUnits, rval)

   KSer = rval(1)
   JSer = rval(2)
   KGer = rval(3)
   JGer = rval(4)

   !     if necessary, set csnofg
   !       csnofg not available from pwater
   !        I2= 26
   !        I4= 1
   !        CALL ITABLE(I2,I1,I4,UUNITS,
   !     M              CSNOFG)
   IF (PWatfg == 0) CSnofg = 0

   !       '0' means multiple canopy feature is not in use,
   !       default to single canopy layer
   IF (NCanpy < 1) NCanpy = 1
   IF (CRvfg == 1) THEN
      !       get monthly values of erosion-related cover -
      !       table-type mon-cover
      DO i = 1, NCanpy
         i2 = 44
         i4 = 12
         CALL rtable(i2, i, i4, UUnits, COverm(1, i))
      END DO
   END IF

   IF (VSivfg/=0) THEN
      !       get monthly values of net vertical sediment
      !       input - table-type mon-nvsi
      i2 = 45
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, NVsim)
      !       convert to internal units
      DO j = 1, 12
         NVsim(j) = NVsim(j) * DElt / 1440.0
      END DO
   END IF

   !     initial detached storage - table-type sed-stor
   i2 = 46
   CALL rtable(i2, i1, i1, UUnits, rval)
   DEts = rval(1)

   !     initialize sediment transport capacity
   IF (SDopfg == 1) THEN
      STcap = DElt60 * KSer * (SUrs / DElt60)**JSer
   ELSE
      STcap = 0.0
   END IF

   IF (OUtlev > 1) THEN
      !       end processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION SEDMNT")
   END IF

END SUBROUTINE psedmt


!     4.2(1).4

SUBROUTINE sedmnt
   USE hspf_scratch_cplse, ONLY: &
         affix, &
         cover, &
         coverm, &
         covmfp, &
         crvfg, &
         csnofg, &
         datim, &
         day, &
         dayfg, &
         delt, &
         delt60, &
         det, &
         dets, &
         drydfg, &
         ivl1, &
         jger, &
         jrer, &
         jser, &
         kger, &
         krer, &
         kser, &
         lsno, &
         messu, &
         mon, &
         msgfl, &
         ncanpy, &
         ndays, &
         nvsi, &
         nvsim, &
         nxtmon, &
         precfp, &
         pwatfg, &
         rainf, &
         rnffp, &
         scrsd, &
         sdopfg, &
         slsdfp, &
         slsed, &
         smpf, &
         snocfp, &
         snocov, &
         snowfg, &
         sofp, &
         sosed, &
         ssfp, &
         stcap, &
         suro, &
         surs, &
         vsivfg, &
         wssd
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Produce and remove sediment from the land surface

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SEDMNT2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: dummy, prec, rain
   INTEGER :: flgval, i, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"PERLND", "SEDMNT"/

   !  + + + EXTERNALS + + +
   EXTERNAL atach, detach, hreqts, sosed1, sosed2

   !     + + + HISTORY + + +
   !     2/19/2004   BRB - corrected NVSI error

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get input time series
   !THJ      PREC= PAD(PRECFP+IVL1)
   reqfg = 2
   tsnam = "PREC  "
   CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, prec)
   IF (CSnofg/=1) THEN
      !       all precipitation is assumed to be rain
      rain = prec
      !       effects of snow are considered
   ELSE IF (SNowfg == 0) THEN
      !         get rainfall and snow cover data from inpad
      !THJ          RAIN  = PAD(RNFFP+IVL1)
      reqfg = 3
      msecnm = "SNOW  "
      tsnam = "RAINF "
      CALL hreqts(RNffp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, rain)
      !THJ          SNOCOV= PAD(SNOCFP+IVL1)
      tsnam = "SNOCOV"
      CALL hreqts(SNocfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SNocov)
   ELSE
      rain = RAinf
      !       snocov is not required
   END IF

   IF (SLsdfp > 0) THEN
      !         snocov is available from snow
      SLsed = PAd(SLsdfp + IVl1)
   ELSE
      SLsed = 0.0
   END IF

   !     get varying parameter values
   DO i = 1, NCanpy
      IF (COvmfp(i) > 0 .AND. CRvfg == -1) COver(i) = PAd(COvmfp(i) + IVl1)
   END DO

   IF (PWatfg == 0) THEN
      !       read time series supplied by pwater
      !THJ        SURO= PAD(SOFP+IVL1)
      msecnm = "PWATER"
      tsnam = "SURO  "
      CALL hreqts(SOfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SUro)
      !THJ        SURS= PAD(SSFP+IVL1)
      tsnam = "SURS  "
      CALL hreqts(SSfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SUrs)

      !       the above time series are available from pwater
   END IF

   !     estimate the quantity of sediment particles detached from the
   !     soil surface by rainfall and augment the detached sediment
   !     storage
   CALL detach(DAyfg, CRvfg, COverm, MOn, NXtmon, DAy, NDays, rain, CSnofg, SNocov, DElt60, SMpf, &
         & KRer, JRer, NCanpy, COver, DEts, DEt)

   IF (DAyfg == 1) THEN
      !       it is the first interval of the day
      !         net vert. input values are allowed to vary throughout the
      !         year
      !         interpolate for the daily value
      !         units are tons/acre-ivl
      !         linearly interpolate nvsi between two values from the
      !         monthly array nvsim(12)
      !         net vert. input values do not vary throughout the year.
      !         nvsi value has been supplied by the run interpreter
      IF (VSivfg/=0) NVsi = dayval(NVsim(MOn), NVsim(NXtmon), DAy, NDays)
      IF (VSivfg == 2 .AND. DRydfg == 1) THEN
         !         last day was dry, add a whole days load in first interval
         !         detailed output will show load added over the whole day.
         dummy = NVsi * (1440.0 / DElt)
         DEts = DEts + dummy
         !         dont accumulate until tomorrow, maybe
         !-error:  NVSI = 0.0
         !-NVSI should not be set to zero
         !-BRB  2/19/2004
      END IF
   END IF

   !     augment the detached sediment storage by external(vertical)
   !     inputs of sediment - dets and detsb units are tons/acre
   dummy = SLsed
   IF (VSivfg < 2) dummy = dummy + NVsi

   DEts = DEts + dummy

   !     washoff of detached sediment from the soil surface
   IF (SDopfg == 1) THEN
      !       use method 1
      CALL sosed1(SUro, SUrs, DElt60, KSer, JSer, KGer, JGer, DEts, WSsd, SCrsd, SOsed, STcap)

   ELSE
      !       use method 2
      CALL sosed2(SUro, DElt60, KSer, JSer, KGer, JGer, DEts, WSsd, SCrsd, SOsed, STcap)
   END IF

   !     attach detached sediment on the surface to the soil matrix
   !     this code has been modified to allow dry day sed load
   !     code modification for chesapeake bay
   IF (DAyfg == 1) THEN
      !       first interval of new day
      !         yesterday was dry, attach detached sediment
      !         on the surface to the soil matrix
      IF (DRydfg == 1) CALL atach(AFfix, DEts)
      !       assume today will be dry
      DRydfg = 1
   END IF

   !       today is wet
   IF (prec > 0.0) DRydfg = 0

END SUBROUTINE sedmnt


!     4.2(1).4.4

SUBROUTINE atach(Affix, Dets)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate attachment or compaction of detached sediment on the
   !     surface.  The calculation is done at the start of each day, if
   !     the previous day was dry

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Affix
   REAL, INTENT(INOUT) :: Dets

   !  + + + ARGUMENT DEFINITIONS + + +
   !     AFFIX  - ???
   !     DETS   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     this subroutine was modified to allow optional
   !     sed loading on dry days (chesapeake bay)
   !     precipitation did not occur during the previous day
   !     the attachment of surface sediment to the soil matrix is
   !     taken into account by decreasing the storage of detached
   !     sediment
   Dets = Dets * (1.0 - Affix)

END SUBROUTINE atach


!     4.2(1).4.1

SUBROUTINE detach(Dayfg, Crvfg, Coverm, Mon, Nxtmon, Day, Ndays, Rain, Csnofg, Snocov, Delt60, &
      & Smpf, Krer, Jrer, Ncanpy, Cover, Dets, Det)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Detach soil by rainfall

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Crvfg
   REAL, INTENT(IN), DIMENSION(12, 5) :: Coverm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(IN) :: Rain
   INTEGER, INTENT(IN) :: Csnofg
   REAL, INTENT(IN) :: Snocov
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Smpf
   REAL, INTENT(IN) :: Krer
   REAL, INTENT(IN) :: Jrer
   INTEGER, INTENT(IN) :: Ncanpy
   REAL, INTENT(INOUT), DIMENSION(5) :: Cover
   REAL, INTENT(INOUT) :: Dets
   REAL, INTENT(OUT) :: Det

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAYFG  - flag for first day or day change
   !     CRVFG  - ???
   !     COVERM - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     RAIN   - ???
   !     CSNOFG - ???
   !     SNOCOV - ???
   !     DELT60 - simulation time interval in hours
   !     SMPF   - ???
   !     KRER   - ???
   !     JRER   - ???
   !     NCANPY - number of canopy layers
   !     COVER  - ???
   !     DETS   - ???
   !     DET    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: cr
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + HISTORY + + +
   !     5/6/2011   PBD - enhanced to handle multiple canopy layers

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      IF (Crvfg == 1) THEN
         !         erosion related cover is allowed to vary throughout the
         !         year
         !         interpolate for the daily value
         !         linearly interpolate cover between two values from the
         !         monthly array coverm(12)
         DO i = 1, Ncanpy
            Cover(i) = dayval(Coverm(Mon, i), Coverm(Nxtmon, i), Day, Ndays)
         END DO
         !         erosion related cover does not vary throughout the year.
         !         cover value has been supplied by the run interpreter
      END IF
   END IF

   IF (Rain > 0.0) THEN
      !       simulate detachment because it is raining
      !       find the proportion of area shielded from raindrop impact by
      !       snowpack and other cover

      !       compute the composite effect of multi-layer cover
      cr = 0.0
      DO i = 1, Ncanpy
         cr = cr + (1.0 - cr) * Cover(i)
      END DO
      IF (Csnofg == 1) THEN
         !         snow is being considered
         !           there is a snowpack
         IF (Snocov > 0.0) cr = cr + (1.0 - cr) * Snocov
      END IF

      !       calculate the rate of soil detachment, delt60= delt/60 -
      !       units are tons/acre-ivl
      Det = Delt60 * (1.0 - cr) * Smpf * Krer * (Rain / Delt60)**Jrer

      !       augment detached sediment storage - units are tons/acre
      Dets = Dets + Det
   ELSE
      !       no rain - either it is snowing or it is "dry"
      Det = 0.0
   END IF

END SUBROUTINE detach


!     4.2(1).15.1.3

SUBROUTINE sdacc(Frmrow, Torow)
   USE hspf_scratch_cplse, ONLY: &
         sdcf1, &
         sdcf3, &
         sdif, &
         slsdfp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section sedmnt

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SEDMNT2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i2

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2

   !       lateral input fluxes are being considered and printed
   IF (SLsdfp > 0) SDif(Torow) = SDif(Torow) + SDif(Frmrow)

   CALL accvec(i2, SDcf1(1, Frmrow), SDcf1(1, Torow))

   CALL accvec(i2, SDcf3(1, Frmrow), SDcf3(1, Torow))

END SUBROUTINE sdacc


!     4.2(1).15.2.4

SUBROUTINE sdprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_cplse, ONLY: &
         bflag, &
         cover, &
         datim, &
         dets, &
         lsno, &
         ncanpy, &
         pflag, &
         sdcf1, &
         sdcf3, &
         sdif, &
         slsdfp, &
         sosed
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units
   !     and print out results.  the arrays pstat1 through
   !     pstat3, piflx, and pcflx1 through pcflx3 have identical
   !     structures to sdst1 through sdst3, sdif, and sdcf1 through
   !     sdcf3 apart from dropping the dimension lev for fluxes

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(INOUT) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UNITFG - output units   1-english, 2-metric
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SEDMNT2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i2
   REAL, DIMENSION(8) :: aprint
   CHARACTER(8), DIMENSION(2) :: ccflx1, ccflx3
   CHARACTER(256), DIMENSION(8) :: chead
   INTEGER, DIMENSION(8) :: clen
   REAL :: coverc, mfacta, mfactb, pdets, psdif
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(2) :: pcflx1, pcflx3

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate, trnvec

   !     + + + HISTORY + + +
   !     5/6/2011   PBD - enhanced to handle multi-layer combined cover

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   ccflx1(1) = "WSSD"
   ccflx1(2) = "SCRSD"
   ccflx3(1) = "DET"
   ccflx3(2) = "NVSI"

   !     dimensionless variables - do not have to be converted

   !     assign conversion constant for dimensional variables
   IF (Unitfg == 1) THEN
      !       english system
      mfacta = 1.0
   ELSE
      !       metric system
      mfacta = 2.241
   END IF

   mfactb = 0.0

   !     convert dimensional variables to external units

   pdets = DEts * mfacta

   !       lateral inflows are being handled
   IF (SLsdfp > 0) psdif = SDif(Lev) * mfacta

   !     computed fluxes
   CALL trnvec(i2, SDcf1(1, Lev), mfacta, mfactb, pcflx1)

   CALL trnvec(i2, SDcf3(1, Lev), mfacta, mfactb, pcflx3)

   !     compute the composite effect of multi-layer cover for reporting
   coverc = 0.0
   DO i = 1, NCanpy
      coverc = coverc + (1.0 - coverc) * COver(i)
   END DO

   !     write to unit printu

   IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** SEDMNT ***")

      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES", 26X, "STORAGE")
      WRITE(Printu, 99003)
      99003 FORMAT(" ", 46X, "DETS", 15X, "COVER")

      IF (Unitfg == 1) THEN
         WRITE(Printu, 99004)
         99004 FORMAT(" ", 43X, "TONS/AC", 12X, "FRACTION")
      ELSE
         WRITE(Printu, 99005)
         99005 FORMAT(" ", 41X, "TONNES/HA", 12X, "FRACTION")
      END IF

      WRITE(Printu, 99006) pdets, coverc
      99006 FORMAT(" ", 40X, 1PG10.3, 10X, g10.3)
   END IF

   IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
      !       compile values for binary printout
      acnt = acnt + 1
      aprint(acnt) = pdets
      chead(acnt) = "DETS"
      clen(acnt) = 4
      acnt = acnt + 1
      aprint(acnt) = coverc
      chead(acnt) = "COVER"
      clen(acnt) = 5
   END IF

   !     total segment wide sediment outflow
   SOsed = pcflx1(1) + pcflx1(2)

   !     fluxes
   IF (SLsdfp > 0) THEN
      !       lateral inflow is considered
      IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
         WRITE(Printu, 99007)
         99007 FORMAT(/, "   FLUXES", 35X, "WASHOFF", 15X, "SCOUR", 5X, "TOTAL", 12X, &
               &"VERTICAL ADDITIONS", 6X, "LATERAL INFLOW")
         WRITE(Printu, 99008)
         99008 FORMAT(" ", 46X, "WSSD", 15X, "SCRSD", 5X, "SOSED", 17X, "DET", 6X, "NVSI", 15X, &
               & "SLSED")

         IF (Unitfg == 1) THEN
            WRITE(Printu, 99009)
            99009 FORMAT(" ", 40X, "   TONS/AC", 10X, "   TONS/AC   TONS/AC", 10X, &
                  &"   TONS/AC   TONS/AC", 10X, "   TONS/AC")
         ELSE
            WRITE(Printu, 99010)
            99010 FORMAT(" ", 40X, " TONNES/HA", 10X, " TONNES/HA TONNES/HA", 10X, &
                  &" TONNES/HA TONNES/HA", 10X, " TONNES/HA")
         END IF

         WRITE(Printu, 99011) pcflx1, SOsed, pcflx3, psdif
         99011 FORMAT(" ", 40X, 1PG10.3, 10X, 2G10.3, 10X, 2G10.3, 10X, g10.3)
      END IF

      IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcflx1(i)
            chead(acnt) = ccflx1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = SOsed
         chead(acnt) = "SOSED"
         clen(acnt) = 5
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcflx3(i)
            chead(acnt) = ccflx3(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = psdif
         chead(acnt) = "SLSED"
         clen(acnt) = 5
      END IF
   ELSE
      !       no lateral inflow considered
      IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
         WRITE(Printu, 99012)
         99012 FORMAT(/, "   FLUXES", 35X, "WASHOFF", 15X, "SCOUR", 5X, "TOTAL", 12X, &
               &"VERTICAL ADDITIONS")
         WRITE(Printu, 99013)
         99013 FORMAT(" ", 46X, "WSSD", 15X, "SCRSD", 5X, "SOSED", 17X, "DET", 6X, "NVSI")

         IF (Unitfg == 1) THEN
            WRITE(Printu, 99014)
            99014 FORMAT(" ", 40X, "   TONS/AC", 10X, "   TONS/AC   TONS/AC", 10X, &
                  &"   TONS/AC   TONS/AC")
         ELSE
            WRITE(Printu, 99015)
            99015 FORMAT(" ", 40X, " TONNES/HA", 10X, " TONNES/HA TONNES/HA", 10X, &
                  &" TONNES/HA TONNES/HA")
         END IF

         WRITE(Printu, 99016) pcflx1, SOsed, pcflx3
         99016 FORMAT(" ", 40X, 1PG10.3, 10X, 2G10.3, 10X, 2G10.3)
      END IF

      IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcflx1(i)
            chead(acnt) = ccflx1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = SOsed
         chead(acnt) = "SOSED"
         clen(acnt) = 5
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcflx3(i)
            chead(acnt) = ccflx3(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(4) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'PERLND  ',LSNO,'SEDMNT  ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "PERLND  ", LSno, "SEDMNT  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(4) = -BFlag(4)
      END IF
      !       WRITE (BINU) I1,'PERLND  ', LSNO,'SEDMNT  ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "PERLND  ", LSno, "SEDMNT  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF

END SUBROUTINE sdprt


!     4.2(1).15.3.3

SUBROUTINE sdrst(Lev)
   USE hspf_scratch_cplse, ONLY: &
         sdcf1, &
         sdcf3, &
         sdif, &
         slsdfp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables
   !     used in material balance check for section sedmnt

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SEDMNT2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i2

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2

   !       lateral input fluxes are being printed
   IF (SLsdfp > 0) SDif(Lev) = 0.0

   CALL setvec(i2, 0.0, SDcf1(1, Lev))

   CALL setvec(i2, 0.0, SDcf3(1, Lev))

END SUBROUTINE sdrst


!     4.2(1).4.2

SUBROUTINE sosed1(Suro, Surs, Delt60, Kser, Jser, Kger, Jger, Dets, Wssd, Scrsd, Sosed, Stcap)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Warning,  this method of computing sediment removal contains a
   !     dimensionally non-homogeneous term (surs+ suro).  this introduces
   !     additional dependence of the results on the simulation interval
   !     delt.  so far, it has only been used with delt of 15 and 5
   !     minutes.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Suro
   REAL, INTENT(IN) :: Surs
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Kser
   REAL, INTENT(IN) :: Jser
   REAL, INTENT(IN) :: Kger
   REAL, INTENT(IN) :: Jger
   REAL, INTENT(INOUT) :: Dets
   REAL, INTENT(INOUT) :: Wssd
   REAL, INTENT(INOUT) :: Scrsd
   REAL, INTENT(OUT) :: Sosed
   REAL, INTENT(INOUT) :: Stcap

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SURO   - surface output
   !     SURS   - ???
   !     DELT60 - simulation time interval in hours
   !     KSER   - ???
   !     JSER   - ???
   !     KGER   - ???
   !     JGER   - ???
   !     DETS   - ???
   !     WSSD   - ???
   !     SCRSD  - ???
   !     SOSED  - ???
   !     STCAP  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: arg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Remove both detached surface sediment and soil matrix by surface
   !     Flow using method 1

   IF (Suro > 0.0) THEN
      !       surface runoff occurs, so sediment and soil matrix
      !       particles may be removed, delt60= delt/60
      !       get argument used in transport equations
      arg = Surs + Suro

      !       calculate capacity for removing detached sediment - units
      !       are tons/acre-ivl
      Stcap = Delt60 * Kser * (arg / Delt60)**Jser

      IF (Stcap > Dets) THEN
         !         there is insufficient detached storage, base sediment
         !         removal on that available, wssd is in tons/acre-ivl
         Wssd = Dets * Suro / arg
      ELSE
         !         there is sufficient detached storage, base sediment
         !         removal on the calculated capacity
         Wssd = Stcap * Suro / arg
      END IF

      Dets = Dets - Wssd

      !       calculate scour of matrix soil by surface runoff -
      !       units are tons/acre-ivl
      Scrsd = Delt60 * Kger * (arg / Delt60)**Jger

      Scrsd = Scrsd * Suro / arg

      !       total removal by runoff
      Sosed = Wssd + Scrsd

   ELSE
      !       no runoff occurs, so no removal by runoff
      Wssd = 0.0
      Scrsd = 0.0
      Sosed = 0.0
      Stcap = 0.0
   END IF

END SUBROUTINE sosed1


!     4.2(1).4.3

SUBROUTINE sosed2(Suro, Delt60, Kser, Jser, Kger, Jger, Dets, Wssd, Scrsd, Sosed, Stcap)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Warning,  this method of computing sediment removal has not
   !     been tested.  but it is dimensionally homogeneous

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Suro
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Kser
   REAL, INTENT(IN) :: Jser
   REAL, INTENT(IN) :: Kger
   REAL, INTENT(IN) :: Jger
   REAL, INTENT(INOUT) :: Dets
   REAL, INTENT(INOUT) :: Wssd
   REAL, INTENT(INOUT) :: Scrsd
   REAL, INTENT(OUT) :: Sosed
   REAL, INTENT(INOUT) :: Stcap

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SURO   - surface output
   !     DELT60 - simulation time interval in hours
   !     KSER   - ???
   !     JSER   - ???
   !     KGER   - ???
   !     JGER   - ???
   !     DETS   - ???
   !     WSSD   - ???
   !     SCRSD  - ???
   !     SOSED  - ???
   !     STCAP  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Remove both detached surface sediment and soil matrix by surface
   !     Flow using method 2
   IF (Suro > 0.0) THEN
      !       surface runoff occurs, so sediment and soil matrix
      !       particles may be removed, delt60= delt/60

      !       calculate capacity for removing detached sediment - units
      !       are tons/acre-ivl
      Stcap = Delt60 * Kser * (Suro / Delt60)**Jser

      IF (Stcap > Dets) THEN
         !         there is insufficient detached storage, base sediment
         !         removal on that available, wssd is in tons/acre-ivl
         Wssd = Dets
         Dets = 0.0
      ELSE
         !         there is sufficient detached storage, base sediment
         !         removal on the calculated capacity
         Wssd = Stcap
         Dets = Dets - Wssd
      END IF

      !       calculate scour of matrix soil by surface runoff -
      !       units are tons/acre-ivl
      Scrsd = Delt60 * Kger * (Suro / Delt60)**Jger

      !       total removal by runoff
      Sosed = Wssd + Scrsd
   ELSE
      !       no runoff occurs, so no removal by runoff
      Wssd = 0.0
      Scrsd = 0.0
      Sosed = 0.0
      Stcap = 0.0
   END IF

END SUBROUTINE sosed2


!     4.2(1).14.3

SUBROUTINE sedtpb
   USE hspf_scratch_cplse, ONLY: &
         csdfp, &
         det, &
         detfp, &
         ivl1, &
         nvsi, &
         nvsifp, &
         scrsd, &
         sosdfp, &
         sosed, &
         wsdfp, &
         wssd
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section SEDMNT.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SEDMNT2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section sedmnt
   IF (WSdfp >= 1) PAd(WSdfp + IVl1) = WSsd

   IF (CSdfp >= 1) PAd(CSdfp + IVl1) = SCrsd

   IF (SOsdfp >= 1) PAd(SOsdfp + IVl1) = SOsed

   IF (DEtfp >= 1) PAd(DEtfp + IVl1) = DEt

   IF (NVsifp >= 1) PAd(NVsifp + IVl1) = NVsi

END SUBROUTINE sedtpb


!     4.2(1).13.4

SUBROUTINE sedtpt
   USE hspf_scratch_cplse, ONLY: &
         cover, &
         covrfp, &
         dets, &
         detsfp, &
         ivl1, &
         ncanpy, &
         stcap, &
         stcfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section SEDMNT.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SEDMNT2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: coverc
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section sedmnt

   IF (DEtsfp >= 1) PAd(DEtsfp + IVl1) = DEts
   IF (STcfp >= 1) PAd(STcfp + IVl1) = STcap
   IF (COvrfp >= 1) THEN
      !       compute the composite effect of multi-layer cover for reporting
      coverc = 0.0
      DO i = 1, NCanpy
         coverc = coverc + (1.0 - coverc) * COver(i)
      END DO
      PAd(COvrfp + IVl1) = coverc
   END IF

END SUBROUTINE sedtpt
