SUBROUTINE pnutrx
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         outlev => crinv2_outlev
   USE hspf_scratch_crhnu, ONLY: &
         adnh4, &
         adnhfg, &
         adpo4, &
         adpofg, &
         amvfg, &
         benrfg, &
         bnh4, &
         bpcntc, &
         bpo4, &
         cvbn, &
         cvbo, &
         cvbp, &
         cvbpc, &
         cvbpn, &
         cvoc, &
         cvon, &
         cvop, &
         delt60, &
         dnust, &
         dnust2, &
         dsnh4, &
         dspo4, &
         kno220, &
         kno320, &
         ktam20, &
         messu, &
         msgfl, &
         nexits, &
         no2fg, &
         nuacnm, &
         nuadfg, &
         nuadpm, &
         nuafxm, &
         nucf1, &
         nucf11, &
         nucf12, &
         nucf3, &
         nucf4, &
         nucf5, &
         nucf6, &
         nucf7, &
         nucf8, &
         nuecnt, &
         nupm1, &
         nupm2, &
         nupm3, &
         nupm4, &
         nupm5, &
         nust, &
         nuwcnt, &
         ono2, &
         opo4, &
         osnh4, &
         ospo4, &
         otam, &
         phflag, &
         phval, &
         phvalm, &
         plkfg, &
         po4fg, &
         rchno, &
         rosnh4, &
         rospo4, &
         rsed, &
         rsnh4, &
         rspo4, &
         sedfg, &
         snh4, &
         spo4, &
         tamfg, &
         uunits, &
         vol
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for the nutrx section of rchres application module

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERISON NUTRX1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i2, i4, j, n, retcod, sclu, sgrp
   INTEGER, DIMENSION(8) :: ival
   REAL :: r0
   REAL, DIMENSION(6) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, mdatbl, omsg, omsti, rtable, zipi, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION NUTRX")
   END IF

   i1 = 1
   r0 = 0.0
   sclu = 348

   !     initialize month-data input
   i = 36
   CALL zipr(i, r0, NUafxm)
   CALL zipr(i, r0, NUacnm)

   !     initialize atmospheric deposition fluxes
   i = 15
   CALL zipr(i, r0, NUcf11)
   CALL zipr(i, r0, NUcf12)

   i = 4
   j = 0
   CALL zipi(i, j, NUecnt)
   CALL zipi(i1, j, NUwcnt)

   !     flags - table-type nut-flags
   i2 = 84
   i4 = 8
   CALL itable(i2, i1, i4, UUnits, ival)
   DO i = 1, 7
      NUpm1(i) = ival(i)
   END DO
   PHflag = ival(8)

   IF ((TAmfg == 0 .AND. (AMvfg == 1 .OR. ADnhfg == 1)) .OR. (PO4fg == 0 .AND. ADpofg == 1)) THEN
      !       error - either: 1) tam is not being simulated, and nh3 volat. or
      !       nh4 adsorption is being simulated; or 2) po4 is not being
      !       simulated, and po4 adsorption is being simulated
      sgrp = 11
      CALL omsti(RChno)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   IF ((ADnhfg == 1 .OR. ADpofg == 1) .AND. SEdfg == 0) THEN
      !       error - sediment associated nh4 and/or po4 is being simulated,
      !       but sediment is not being simulated in section sedtrn
      sgrp = 12
      CALL omsti(RChno)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   !     atmospheric deposition flags - table-type nut-ad-flags
   i2 = 85
   i4 = 6
   CALL itable(i2, i1, i4, UUnits, NUadfg)

   !     read in month-data tables where necessary
   DO j = 1, 3
      n = 2 * (j - 1) + 1
      IF (NUadfg(n) > 0) THEN
         !         monthly flux must be read
         CALL mdatbl(NUadfg(n), NUafxm(1, j), retcod)
         !         convert units to internal - not done by MDATBL
         IF (UUnits == 1) THEN
            !           convert from lb/ac.day to mg.ft3/l.ft2.ivl
            DO i = 1, 12
               NUafxm(i, j) = NUafxm(i, j) * 0.3677 * DElt60 / 24.0
            END DO
         ELSE IF (UUnits == 2) THEN
            !           convert from kg/ha.day to mg.m3/l.m2.ivl
            DO i = 1, 12
               NUafxm(i, j) = NUafxm(i, j) * 0.1 * DElt60 / 24.0
            END DO
         END IF
      END IF
      !         monthly ppn conc must be read
      IF (NUadfg(n + 1) > 0) CALL mdatbl(NUadfg(n + 1), NUacnm(1, j), retcod)
   END DO

   !     conversion factors - table-type conv-val1
   i2 = 86
   i4 = 4
   CALL rtable(i2, i1, i4, UUnits, rval)

   CVbo = rval(1)
   CVbpc = rval(2)
   CVbpn = rval(3)
   BPcntc = rval(4)

   !     calculate derived values
   CVbp = (31.0 * BPcntc) / (1200.0 * CVbpc)
   CVbn = 14.0 * CVbpn * CVbp / 31.0
   CVoc = BPcntc / (100.0 * CVbo)
   CVon = CVbn / CVbo
   CVop = CVbp / CVbo

   IF ((BEnrfg == 1) .OR. (PLkfg > 0)) THEN
      !       benthal release parms - table-type nut-benparm
      i2 = 87
      i4 = 5
      CALL rtable(i2, i1, i4, UUnits, NUpm2)

      !       convert units from 1/hr to 1/ivl
      DO i = 1, 4
         NUpm2(i) = NUpm2(i) * DElt60
      END DO

   END IF

   !     nitrification parameters - table-type nut-nitdenit
   i2 = 88
   i4 = 6
   CALL rtable(i2, i1, i4, UUnits, NUpm4)

   !     convert units from 1/hr to 1/ivl
   KTam20 = KTam20 * DElt60
   KNo220 = KNo220 * DElt60
   KNo320 = KNo320 * DElt60

   IF (TAmfg == 1 .AND. AMvfg == 1) THEN
      !       ammonia volatilization parameters table nut-nh3volat
      i2 = 89
      i4 = 2
      CALL rtable(i2, i1, i4, UUnits, NUpm5)

   END IF

   IF (TAmfg == 1 .AND. PHflag == 3) THEN
      !       monthly ph values table mon-phval
      i2 = 94
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, PHvalm)

   END IF

   IF ((TAmfg == 1 .AND. ADnhfg == 1) .OR. (PO4fg == 1 .AND. ADpofg == 1)) THEN
      !       bed sediment concentrations of nh4 and po4 - table nut-bedconc
      i2 = 90
      i4 = 6
      CALL rtable(i2, i1, i4, UUnits, rval)

      !       convert concentrations from mg/kg to internal units of mg/mg
      DO i = 1, 6
         NUpm3(i) = rval(i) / 1.0E6
      END DO

      !       initialize adsorbed nutrient mass storages in bed
      RSnh4(8) = 0.0
      RSpo4(8) = 0.0
      DO i = 5, 7
         RSnh4(i) = BNh4(i - 4) * RSed(i)
         RSpo4(i) = BPo4(i - 4) * RSed(i)
         RSnh4(8) = RSnh4(8) + RSnh4(i)
         RSpo4(8) = RSpo4(8) + RSpo4(i)
      END DO

      !       adsorption parameters - table-type nut-adsparm
      i2 = 91
      i4 = 6
      CALL rtable(i2, i1, i4, UUnits, rval)

      !       convert adsorption parameters from ml/g to internal units of l/mg
      DO i = 1, 6
         NUadpm(i) = rval(i) / 1.0E6
      END DO

   END IF

   !     initial conditions - table-type nut-dinit
   i2 = 92
   i4 = 5
   CALL rtable(i2, i1, i4, UUnits, rval)

   !     assign concentrations and initialize nutrient mass storages
   DO i = 1, 4
      DNust(i) = rval(i)
      DNust2(i) = REAL(DNust(i) * VOl, KIND=KIND(DNust2(i)))
   END DO
   IF (TAmfg == 1) THEN
      !       do the tam-associated initial values (nh4 nh3 phval)
      PHval = rval(5)
      !       assume nh4 and nh3 are 0.99 x tam and 0.01 x tam respectively
      DNust(5) = 0.99 * DNust(2)
      DNust2(5) = REAL(DNust(5) * VOl, KIND=KIND(DNust2(5)))
      DNust(6) = 0.01 * DNust(2)
      DNust2(6) = REAL(DNust(6) * VOl, KIND=KIND(DNust2(6)))
   END IF

   IF ((TAmfg == 1 .AND. ADnhfg == 1) .OR. (PO4fg == 1 .AND. ADpofg == 1)) THEN
      !       suspended sediment concentrations of nh4 and po4 - table nut-adsinit
      !       (input concentrations are mg/kg - these are converted to mg/mg for
      !       internal computations)
      i2 = 93
      i4 = 6
      CALL rtable(i2, i1, i4, UUnits, rval)

      DO i = 1, 3
         SNh4(i) = rval(i) / 1.0E6
         SPo4(i) = rval(i + 3) / 1.0E6
      END DO
      !       initialize adsorbed nutrient mass storages in suspension
      RSnh4(4) = 0.0
      RSpo4(4) = 0.0
      DO i = 1, 3
         RSnh4(i) = SNh4(i) * RSed(i)
         RSpo4(i) = SPo4(i) * RSed(i)
         RSnh4(4) = RSnh4(4) + RSnh4(i)
         RSpo4(4) = RSpo4(4) + RSpo4(i)
      END DO
      !       initialize totals on sand, silt, clay, and grand total
      RSnh4(9) = RSnh4(1) + RSnh4(5)
      RSnh4(10) = RSnh4(2) + RSnh4(6)
      RSnh4(11) = RSnh4(3) + RSnh4(7)
      RSnh4(12) = RSnh4(4) + RSnh4(8)
      RSpo4(9) = RSpo4(1) + RSpo4(5)
      RSpo4(10) = RSpo4(2) + RSpo4(6)
      RSpo4(11) = RSpo4(3) + RSpo4(7)
      RSpo4(12) = RSpo4(4) + RSpo4(8)

   END IF

   !     initialize total storages of nutrients in reach
   NUst(1, 1) = DNust2(1)
   NUst(2, 1) = DNust2(2)
   IF (ADnhfg == 1) NUst(2, 1) = NUst(2, 1) + RSnh4(4)
   NUst(3, 1) = DNust2(3)
   NUst(4, 1) = DNust2(4)
   IF (ADpofg == 1) NUst(4, 1) = NUst(4, 1) + RSpo4(4)

   !     initialize nutrient flux if nutrient is not simulated
   IF (TAmfg == 0) THEN
      NUcf1(2, 1) = 0.0
      DO n = 1, NExits
         OTam(n) = 0.0
      END DO
   END IF
   IF (ADnhfg == 0) THEN
      DO i = 1, 4
         ROsnh4(i) = 0.0
         DSnh4(i) = 0.0
         ADnh4(i) = 0.0
      END DO
      DO n = 1, NExits
         OSnh4(n, 1) = 0.0
         OSnh4(n, 2) = 0.0
         OSnh4(n, 3) = 0.0
         OSnh4(n, 4) = 0.0
      END DO
   END IF

   IF (NO2fg == 0) THEN
      NUcf1(3, 1) = 0.0
      DO n = 1, NExits
         ONo2(n) = 0.0
      END DO
   END IF

   IF (PO4fg == 0) THEN
      NUcf1(4, 1) = 0.0
      DO n = 1, NExits
         OPo4(n) = 0.0
      END DO
   END IF
   IF (ADpofg == 0) THEN
      DO i = 1, 4
         ROspo4(i) = 0.0
         DSpo4(i) = 0.0
         ADpo4(i) = 0.0
      END DO
      DO n = 1, NExits
         OSpo4(n, 1) = 0.0
         OSpo4(n, 2) = 0.0
         OSpo4(n, 3) = 0.0
         OSpo4(n, 4) = 0.0
      END DO
   END IF

   !     initialize nutrient process fluxes (including ads/des and dep/scour)
   DO i = 1, 6
      NUcf4(i, 1) = 0.0
      NUcf5(i, 1) = 0.0
      NUcf7(i, 1) = 0.0
   END DO
   NUcf4(7, 1) = 0.0
   NUcf5(7, 1) = 0.0
   NUcf5(8, 1) = 0.0
   NUcf6(1, 1) = 0.0
   DO i = 1, 4
      DO j = 1, 2
         NUcf3(i, j, 1) = 0.0
         NUcf8(i, j, 1) = 0.0
      END DO
   END DO

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION NUTRX")
   END IF

END SUBROUTINE pnutrx


!     4.2(3).7.2

SUBROUTINE nutrx
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_scratch_crhnu, ONLY: &
         adnh4, &
         adnhfg, &
         adnhpm, &
         adpo4, &
         adpofg, &
         adpopm, &
         amvfg, &
         anaer, &
         avdepe, &
         bendox, &
         benrfg, &
         bnh4, &
         bnrbod, &
         bnrpo4, &
         bnrtam, &
         boddox, &
         bodno3, &
         bodox, &
         bodpo4, &
         bodtam, &
         bpo4, &
         brpo4, &
         brtam, &
         cvoc, &
         cvon, &
         cvop, &
         datim, &
         day, &
         dayfg, &
         decbod, &
         decco2, &
         delt60, &
         delts, &
         denbod, &
         denfg, &
         denno3, &
         denoxt, &
         depcor, &
         depscr, &
         dox, &
         dsnh4, &
         dspo4, &
         eovol, &
         erovol, &
         expnvg, &
         expnvl, &
         hydrfg, &
         ino2, &
         ino2fp, &
         ino3, &
         ino3fp, &
         ipo4, &
         ipo4fp, &
         isnh4, &
         isnhfp, &
         ispo4, &
         ispofp, &
         itam, &
         itamfp, &
         ivl1, &
         kno220, &
         kno320, &
         korea, &
         ktam20, &
         messu, &
         mon, &
         msgfl, &
         ndays, &
         nexits, &
         nh3, &
         nh4, &
         nitdox, &
         nitno2, &
         nitno3, &
         nittam, &
         no2, &
         no2fg, &
         no3, &
         nuacfp, &
         nuacnm, &
         nuaddr, &
         nuadep, &
         nuadfg, &
         nuadwt, &
         nuaffp, &
         nuafxm, &
         nuecnt, &
         nutfg, &
         nxtmon, &
         ono2, &
         ono3, &
         opo4, &
         osed, &
         osnh4, &
         ospo4, &
         otam, &
         ph, &
         phfg, &
         phflag, &
         phval, &
         phvalm, &
         phvfp, &
         po4, &
         po4fg, &
         prec, &
         precfp, &
         rchno, &
         readox, &
         rono2, &
         rono3, &
         ropo4, &
         rosed, &
         rosnh4, &
         rospo4, &
         rotam, &
         rsed, &
         rsnh4, &
         rspo4, &
         safp, &
         sarea, &
         scrfac, &
         sedfg, &
         snh4, &
         snkbod, &
         sovol, &
         spo4, &
         srovol, &
         stcor, &
         tam, &
         tamfg, &
         tcden, &
         tcnit, &
         tnucf1, &
         tnucf2, &
         tnuif, &
         totbod, &
         totdox, &
         totno3, &
         totpo4, &
         tottam, &
         tw, &
         vol, &
         volnh3, &
         vols, &
         wdfp, &
         wind
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine primary inorganic nitrogen and phosphorus balances

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NUTRX2 + + +

   !  + + + SAVES + + +
   CHARACTER(20), DIMENSION(2), SAVE :: nutid
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: avdepm, benpo4, bentam, decnit, decpo4, dodemd, dumxxx, inno3, inpo4, intam, nh3vlt, &
         & no2ntc, no3de, no3nit, nuadcn, nuadfx, tamnit, tmpnh3, tmpnh4, tmpno2, tmpno3, tmppo4, &
         & tmptam, totnm1, totnm2, totnm3, totpm1, totpm2, totpm3, twkelv, volsp
   REAL(KIND=REAL64) :: dno2, dno3, dpo4, dtam
   INTEGER :: flgval, fpt, i, j, k, n, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA nutid/"NH4                 ", "PO4                 "/
   DATA tssub/1, 1/
   DATA optyp, secnam/"RCHRES", "NUTRX "/

   !  + + + EXTERNALS + + +
   EXTERNAL addsnu, advect, advnut, ammion, benth, decbal, denit, hreqts, nh3vol, nitrif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     single precision version of vol

   volsp = REAL(VOl, KIND=KIND(volsp))

   !     get time series
   IF (PRecfp >= 1) THEN
      !       precipitation is input
      PRec = PAd(PRecfp + IVl1)
   ELSE
      !       no precipitation
      PRec = 0.0
   END IF
   IF (HYdrfg == 0) THEN
      !       section hydr is inactive, so sarea must be on the pad if needed
      !THJ        SAREA= PAD(SAFP+IVL1)
      reqfg = 3
      tsnam = "SAREA "
      msecnm = "HYDR  "
      CALL hreqts(SAfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SArea)
   END IF

   !     compute atmospheric deposition influx
   DO i = 1, 3
      n = 2 * (i - 1) + 1
      !       dry deposition
      IF (NUadfg(n) <= -1) THEN
         !THJ          NUADDR(I)= SAREA*PAD(NUAFFP(I)+IVL1)
         reqfg = 4
         tsnam = "NUADFX"
         opfgnm = "NUADFG"
         CALL hreqts(NUaffp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, NUadfg(n), nuadfx)
         NUaddr(i) = SArea * nuadfx
      ELSE IF (NUadfg(n) >= 1) THEN
         NUaddr(i) = SArea * dayval(NUafxm(MOn, i), NUafxm(NXtmon, i), DAy, NDays)
      ELSE
         NUaddr(i) = 0.0
      END IF
      !       wet deposition
      IF (NUadfg(n + 1) <= -1) THEN
         !THJ      NUADWT(I)= PREC*SAREA*PAD(NUACFP(I)+IVL1)
         reqfg = 4
         tsnam = "NUADCN"
         opfgnm = "NUADFG"
         CALL hreqts(NUacfp(i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, NUadfg(n + 1), nuadcn)
         NUadwt(i) = PRec * SArea * nuadcn
      ELSE IF (NUadfg(n + 1) >= 1) THEN
         NUadwt(i) = PRec * SArea * dayval(NUacnm(MOn, i), NUacnm(NXtmon, i), DAy, NDays)
      ELSE
         NUadwt(i) = 0.0
      END IF
      NUadep(i) = NUaddr(i) + NUadwt(i)
   END DO

   !     get inflowing material from pad
   IF (INo3fp > 0) THEN
      INo3 = PAd(INo3fp + IVl1)
   ELSE
      INo3 = 0.0
   END IF
   TNuif(1) = INo3

   inno3 = INo3 + NUadep(1)

   IF (NUtfg == 2 .AND. AVdepe < STcor) THEN
      !       water level is low and using option, save conc for later
      tmpno3 = NO3
      tmptam = TAm
      tmpno2 = NO2
      tmppo4 = PO4
      tmpnh4 = NH4
      tmpnh3 = NH3
   END IF

   !     advect nitrate
   dno3 = NO3
   CALL advect(inno3, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, dno3, ROno3, ONo3)
   NO3 = REAL(dno3, KIND=KIND(NO3))
   TNucf1(1) = ROno3
   IF (NExits > 1) THEN
      DO n = 1, NExits
         TNucf2(n, 1) = ONo3(n)
      END DO
   END IF

   IF (TAmfg/=0) THEN
      IF (ITamfp > 0) THEN
         ITam = PAd(ITamfp + IVl1)
      ELSE
         ITam = 0.0
      END IF

      intam = ITam + NUadep(2)

      !       advect total ammonia
      dtam = TAm
      CALL advect(intam, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, dtam, ROtam, OTam)
      TAm = REAL(dtam, KIND=KIND(TAm))
   END IF

   IF (NO2fg/=0) THEN
      IF (INo2fp > 0) THEN
         INo2 = PAd(INo2fp + IVl1)
      ELSE
         INo2 = 0.0
      END IF
      TNuif(3) = INo2

      !       advect nitrite
      dno2 = NO2
      CALL advect(INo2, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, dno2, ROno2, ONo2)
      NO2 = REAL(dno2, KIND=KIND(NO2))
      TNucf1(3) = ROno2
      IF (NExits > 1) THEN
         DO n = 1, NExits
            TNucf2(n, 3) = ONo2(n)
         END DO
      END IF
   END IF

   IF (PO4fg/=0) THEN
      IF (IPo4fp > 0) THEN
         IPo4 = PAd(IPo4fp + IVl1)
      ELSE
         IPo4 = 0.0
      END IF

      inpo4 = IPo4 + NUadep(3)

      !       advect ortho-phosphorus
      dpo4 = PO4
      CALL advect(inpo4, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, dpo4, ROpo4, OPo4)
      PO4 = REAL(dpo4, KIND=KIND(PO4))
   END IF

   IF (ADpofg/=0) THEN
      !       advect adsorbed phosphate

      !       zero the accumulators
      ISpo4(4) = 0.0
      DSpo4(4) = 0.0
      ROspo4(4) = 0.0
      IF (NExits > 1) THEN
         DO n = 1, NExits
            OSpo4(n, 4) = 0.0
         END DO
      END IF

      !       repeat for each sediment fraction

      DO j = 1, 3
         !         get data on sediment-associated phosphate
         fpt = ISpofp(j)

         IF (fpt > 0) THEN
            ISpo4(j) = PAd(fpt + IVl1)
         ELSE
            ISpo4(j) = 0.0
         END IF

         CALL advnut(ISpo4(j), RSed(j), RSed(j + 3), DEpscr(j), ROsed(j), OSed(1, j), NExits, RChno&
               , &
               & MEssu, MSgfl, DAtim, nutid(2), j, RSpo4(j), RSpo4(j + 4), BPo4(j), NUecnt(3), &
               & SPo4(j), DSpo4(j), ROspo4(j), OSpo4(1, j))

         ISpo4(4) = ISpo4(4) + ISpo4(j)
         DSpo4(4) = DSpo4(4) + DSpo4(j)
         ROspo4(4) = ROspo4(4) + ROspo4(j)
         IF (NExits > 1) THEN
            DO n = 1, NExits
               OSpo4(n, 4) = OSpo4(n, 4) + OSpo4(n, j)
            END DO
         END IF
      END DO

      TNuif(4) = IPo4 + ISpo4(4)
      TNucf1(4) = ROpo4 + ROspo4(4)
      IF (NExits > 1) THEN
         DO n = 1, NExits
            TNucf2(n, 4) = OPo4(n) + OSpo4(n, 4)
         END DO
      END IF
   ELSE
      !       no adsorbed fraction
      TNuif(4) = IPo4
      TNucf1(4) = ROpo4
      IF (NExits > 1) THEN
         DO n = 1, NExits
            TNucf2(n, 4) = OPo4(n)
         END DO
      END IF
   END IF

   IF (TAmfg/=0 .AND. ADnhfg/=0) THEN
      !       advect adsorbed ammonium

      !       zero the accumulators
      ISnh4(4) = 0.0
      DSnh4(4) = 0.0
      ROsnh4(4) = 0.0
      IF (NExits > 1) THEN
         DO n = 1, NExits
            OSnh4(n, 4) = 0.0
         END DO
      END IF

      !       repeat for each sediment fraction

      DO j = 1, 3
         !         get data on sediment-associated ammonium
         fpt = ISnhfp(j)

         IF (fpt > 0) THEN
            ISnh4(j) = PAd(fpt + IVl1)
         ELSE
            ISnh4(j) = 0.0
         END IF

         CALL advnut(ISnh4(j), RSed(j), RSed(j + 3), DEpscr(j), ROsed(j), OSed(1, j), NExits, RChno&
               , &
               & MEssu, MSgfl, DAtim, nutid(1), j, RSnh4(j), RSnh4(j + 4), BNh4(j), NUecnt(3), &
               & SNh4(j), DSnh4(j), ROsnh4(j), OSnh4(1, j))

         ISnh4(4) = ISnh4(4) + ISnh4(j)
         DSnh4(4) = DSnh4(4) + DSnh4(j)
         ROsnh4(4) = ROsnh4(4) + ROsnh4(j)
         IF (NExits > 1) THEN
            DO n = 1, NExits
               OSnh4(n, 4) = OSnh4(n, 4) + OSnh4(n, j)
            END DO
         END IF

      END DO

      TNuif(2) = ITam + ISnh4(4)
      TNucf1(2) = ROtam + ROsnh4(4)
      IF (NExits > 1) THEN
         DO n = 1, NExits
            TNucf2(n, 2) = OTam(n) + OSnh4(n, 4)
         END DO
      END IF
   ELSE
      !       no adsorbed fraction
      TNuif(2) = ITam
      TNucf1(2) = ROtam
      IF (NExits > 1) THEN
         DO n = 1, NExits
            TNucf2(n, 2) = OTam(n)
         END DO
      END IF
   END IF

   IF (TAmfg/=0) THEN
      !       calculate ammonia ionization in water column

      !       get ph values

      !       casentry phflag
      SELECT CASE (PHflag)
      CASE (1)
      CASE (2)
         GOTO 50
      CASE (3)

         !       case 3
         !         12 user-supplied monthly values

         !           interpolate a new value
         IF (DAyfg == 1) PHval = dayval(PHvalm(MOn), PHvalm(NXtmon), DAy, NDays)
         GOTO 50
      END SELECT

      !       case 1
      !         time series value
      IF (PHfg == 1) THEN
         !           use value computed in last time step
         PHval = PH
      ELSE
         !           need an input time series
         reqfg = 5
         tsnam = "PHVAL "
         msecnm = "PHCARB"
         opfgnm = "PHFLAG"
         CALL hreqts(PHvfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, PHflag, PHval)

         !       case 2
         !         user-supplied value, read in by run interpreter
      END IF

      !       end case

      !       compute ammonia ionization

      50 CALL ammion(TW, PHval, TAm, NH3, NH4)

   END IF

   IF (AVdepe > 0.17) THEN
      IF (BEnrfg/=0) THEN
         !         simulate benthal release of inorganic nitrogen and
         !         ortho-phosphorus; and compute associated fluxes
         IF (TAmfg/=0) THEN
            CALL benth(DOx, ANaer, BRtam, SCrfac, DEpcor, TAm, bentam)
            BNrtam = bentam * volsp
            !           benthal release of inorganic n not simulated
         END IF

         IF (PO4fg/=0) THEN
            CALL benth(DOx, ANaer, BRpo4, SCrfac, DEpcor, PO4, benpo4)
            BNrpo4 = benpo4 * volsp
         END IF
         !         benthal releases are not considered
      END IF

      IF (TAmfg/=0) THEN
         IF (AMvfg/=0) THEN
            !           compute ammonia volatilization

            !           get windspeed value
            !BRB        WIND= PAD(WDFP + IVL1)
            reqfg = 2
            tsnam = "WIND  "
            CALL hreqts(WDfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, flgval, WInd)

            !           convert water temperature to degrees kelvin and depth to meters
            twkelv = TW + 273.16
            avdepm = AVdepe * 0.3048

            CALL nh3vol(EXpnvg, EXpnvl, KOrea, WInd, DElt60, DElts, avdepm, twkelv, TW, PHval, &
                  & TAm, nh3vlt)

            VOlnh3 = -nh3vlt * volsp
         ELSE
            VOlnh3 = 0.0
         END IF

         !         calculate amount of nitrification; nitrification does not
         !         take place if the do concentration is less than 2.0 mg/l
         CALL nitrif(KTam20, TCnit, TW, NO2fg, KNo220, TAm, NO2, NO3, DOx, dodemd, tamnit, no2ntc, &
               & no3nit)

         !         compute nitrification fluxes
         NItdox = -dodemd * volsp
         NIttam = -tamnit * volsp
         NItno2 = no2ntc * volsp
         NItno3 = no3nit * volsp
         !         ammonia is not simulated; volatilization and
         !         nitrification of tam are not considered

      END IF

      IF (DEnfg/=0) THEN
         !         consider denitrification processes, and compute associated fluxes
         CALL denit(KNo320, TCden, TW, DOx, DEnoxt, NO3, no3de)

         DEnno3 = -no3de * volsp

      END IF

      !       calculate amount of inorganic constituents released by
      !       bod decay in reach water
      decnit = BOdox * CVon
      decpo4 = BOdox * CVop
      DEcco2 = BOdox * CVoc

      !       update state variables of inorganic constituents which
      !       are end products of bod decay; and compute associated fluxes
      CALL decbal(TAmfg, PO4fg, decnit, decpo4, TAm, NO3, PO4)

      IF (TAmfg/=0) THEN
         BOdtam = decnit * volsp
      ELSE
         BOdno3 = decnit * volsp
      END IF

      IF (PO4fg == 1) BOdpo4 = decpo4 * volsp

      !         compute adsorption/desorption of phosphate

      !         computation of phosphate adsorption/desorption is not necessary
      IF (PO4fg/=0 .AND. SEdfg/=0 .AND. ADpofg/=0) CALL addsnu(volsp, RSed(1), ADpopm(1), PO4, &
            & SPo4(1), dumxxx, ADpo4(1))

      IF (TAmfg/=0 .AND. SEdfg/=0 .AND. ADnhfg/=0) THEN
         !         compute adsorption/desorption of ammonium

         !         first compute ammonia ionization

         CALL ammion(TW, PHval, TAm, NH3, NH4)
         CALL addsnu(volsp, RSed(1), ADnhpm(1), NH4, SNh4(1), TAm, ADnh4(1))

         !         then re-compute ammonia ionization

         CALL ammion(TW, PHval, TAm, NH3, NH4)
         !         computation of ammonium adsorption/desorption is not wanted
      END IF

   ELSE
      !       too little water is in reach to warrant simulation
      !       of quality processes
      decnit = 0.0
      decpo4 = 0.0
      DEcco2 = 0.0
      NItdox = 0.0
      DEnbod = 0.0
      NIttam = 0.0
      BNrtam = 0.0
      VOlnh3 = 0.0
      BOdtam = 0.0
      NItno2 = 0.0
      NItno3 = 0.0
      DEnno3 = 0.0
      BOdno3 = 0.0
      BNrpo4 = 0.0
      BOdpo4 = 0.0

      DO k = 1, 4
         ADnh4(k) = 0.0
         ADpo4(k) = 0.0
      END DO

   END IF
   IF (NUtfg == 2 .AND. AVdepe < STcor) THEN
      !       water level is low and using option
      !       don't recalc concentration
      NO3 = tmpno3
      TAm = tmptam
      NO2 = tmpno2
      PO4 = tmppo4
      NH4 = tmpnh4
      NH3 = tmpnh3
   END IF

   TOtdox = REadox + BOddox + BEndox + NItdox
   TOtbod = DEcbod + BNrbod + SNkbod + DEnbod
   TOtno3 = NItno3 + DEnno3 + BOdno3
   TOttam = NIttam + VOlnh3 + BNrtam + BOdtam
   TOtpo4 = BNrpo4 + BOdpo4

   IF (PO4fg/=0 .AND. SEdfg/=0 .AND. ADpofg/=0) THEN
      !       find total quantity of phosphate on various forms of sediment
      totpm1 = 0.0
      totpm2 = 0.0
      totpm3 = 0.0

      DO j = 1, 3
         !         compute mass of phosphate adsorbed to each suspended fraction
         RSpo4(j) = SPo4(j) * RSed(j)
         !         compute mass of phosphate adsorbed to each bed fraction
         RSpo4(j + 4) = BPo4(j) * RSed(j + 3)
         !         compute total mass of phosphate on each sediment fraction
         RSpo4(j + 8) = RSpo4(j) + RSpo4(j + 4)

         totpm1 = totpm1 + RSpo4(j)
         totpm2 = totpm2 + RSpo4(j + 4)
         totpm3 = totpm3 + RSpo4(j + 8)
      END DO

      !       compute total suspended phosphate
      RSpo4(4) = totpm1
      !       compute total bed phosphate
      RSpo4(8) = totpm2
      !       compute total sediment-associated phosphate
      RSpo4(12) = totpm3
   END IF

   IF (TAmfg/=0 .AND. SEdfg/=0 .AND. ADnhfg/=0) THEN
      !       find total amount of ammonium on various forms of sediment
      totnm1 = 0.0
      totnm2 = 0.0
      totnm3 = 0.0

      DO j = 1, 3
         !         compute mass of ammonium adsorbed to each suspended fraction
         RSnh4(j) = SNh4(j) * RSed(j)
         !         compute mass of ammonium adsorbed to each bed fraction
         RSnh4(j + 4) = BNh4(j) * RSed(j + 3)
         !         compute total mass of ammonium on each sediment fraction
         RSnh4(j + 8) = RSnh4(j) + RSnh4(j + 4)

         totnm1 = totnm1 + RSnh4(j)
         totnm2 = totnm2 + RSnh4(j + 4)
         totnm3 = totnm3 + RSnh4(j + 8)
      END DO

      !       compute total suspended ammonium
      RSnh4(4) = totnm1
      !       compute total bed ammonium
      RSnh4(8) = totnm2
      !       compute total sediment-associated ammonium
      RSnh4(12) = totnm3
   END IF

END SUBROUTINE nutrx


!     4.2(3).7.2.8

SUBROUTINE addsnu(Vol, Rsed, Adpm, Dnut, Snut, Dnutxx, Adnut)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate exchange of nutrient (phosphate or ammonium) between the
   !     dissolved state and adsorption on suspended sediment- 3 adsorption
   !     sites are considered: 1- suspended sand  2- susp. silt
   !     3- susp. clay
   !      assumes instantaneous linear equilibrium

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Vol
   REAL, INTENT(IN), DIMENSION(3) :: Rsed
   REAL, INTENT(IN), DIMENSION(3) :: Adpm
   REAL, INTENT(INOUT) :: Dnut
   REAL, INTENT(INOUT), DIMENSION(3) :: Snut
   REAL, INTENT(INOUT) :: Dnutxx
   REAL, INTENT(OUT), DIMENSION(4) :: Adnut

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VOL    - volume of water in reach above bed
   !     RSED   - storage of sediment fraction suspended in water column
   !     ADPM   - nutrient partition coefficient for sediment fraction j
   !     DNUT   - dissolved nutrient concentration in reach water
   !     SNUT   - concentration of nutrient adsorbed to sediment fractions
   !     DNUTXX - ???
   !     ADNUT  - flux of nutrient adsorbed (+) or desorbed (-) from each
   !              suspended sediment fraction (1-3) and from total suspended
   !              sediment (4)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: denom, dnutin, num, temp
   INTEGER :: j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Vol > 0.0) THEN
      !       adsorption/desorption can take place

      !       establish nutrient equilibrium between reach water and suspended
      !       sediment; first find the new dissolved nutrient conc. in reach water
      dnutin = Dnut
      num = Vol * Dnut
      denom = Vol

      DO j = 1, 3

         IF (Rsed(j) > 0.0) THEN
            !           accumulate terms for numerator and denominator
            !           in dnut equation
            num = num + Snut(j) * Rsed(j)
            denom = denom + Adpm(j) * Rsed(j)
         END IF

      END DO

      !       calculate new dissolved concentration-units are mg/l
      Dnut = num / denom
      !       also calculate new tam conc if doing nh4 adsorption
      Dnutxx = Dnutxx - (dnutin - Dnut)

      !       calculate new conc on each sed class and the corresponding
      !       adsorption/desorption flux
      Adnut(4) = 0.0

      DO j = 1, 3

         IF (Rsed(j) > 0.0) THEN
            !           this sediment class is present-calculate data
            !           pertaining to it

            !           new concentration
            temp = Dnut * Adpm(j)

            !           quantity of material transferred
            Adnut(j) = (temp - Snut(j)) * Rsed(j)
            Snut(j) = temp

            !           accumulate total adsorption/desorption flux above bed
            Adnut(4) = Adnut(4) + Adnut(j)

         ELSE
            !           this sediment class is absent
            Adnut(j) = 0.0
            !           snut(j) is unchanged-"undefined"
         END IF
      END DO

   ELSE
      !       no water, no adsorption/desorption

      DO j = 1, 4
         Adnut(j) = 0.0
         !         snut(1 thru 3) and dnut should already have been set to
         !         undefined values
      END DO

   END IF

END SUBROUTINE addsnu


!     4.2(3).7.2.5

SUBROUTINE advnut(Isnut, Rsed, Bsed, Depscr, Rosed, Osed, Nexits, Rchno, Messu, Msgfl, Datim, &
      & Nutid, J, Rsnuts, Rbnuts, Bnut, Ecnt, Snut, Dsnut, Rosnut, Osnut)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the advective processes, including deposition and
   !     scour for the inorganic nutrient adsorbed to one sediment size
   !     fraction

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Isnut
   REAL, INTENT(IN) :: Rsed
   REAL, INTENT(IN) :: Bsed
   REAL, INTENT(IN) :: Depscr
   REAL, INTENT(IN) :: Rosed
   REAL, INTENT(IN), DIMENSION(5) :: Osed
   INTEGER, INTENT(IN) :: Nexits
   INTEGER, INTENT(IN) :: Rchno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   CHARACTER(20), INTENT(IN) :: Nutid
   INTEGER, INTENT(IN) :: J
   REAL, INTENT(IN) :: Rsnuts
   REAL, INTENT(IN) :: Rbnuts
   REAL, INTENT(IN) :: Bnut
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Ecnt
   REAL, INTENT(INOUT) :: Snut
   REAL, INTENT(INOUT) :: Dsnut
   REAL, INTENT(INOUT) :: Rosnut
   REAL, INTENT(OUT), DIMENSION(5) :: Osnut

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ISNUT  - inflow of adsorbed nutrient to the rchres as a result
   !              of inflowing sediment fraction, expressed as mg.ft3/l.ivl
   !              or mg.m3/l.ivl
   !     RSED   - amount of sediment fraction in suspension at end of
   !              interval expressed in mg.ft3/l or mg.m3/l
   !     BSED   - amount of sediment fraction in bed at end of interval
   !              expressed in mg.ft3/l or mg.m3/l
   !     DEPSCR - amount of depositon (-) or scour (+) of sediment fraction
   !              occurring during interval, expressed as mg.ft3/l or mg.m3/l
   !     ROSED  - amount of sediment fraction contained in outflow from the
   !              rchres during interval, expressed as mg.ft3/l.ivl or
   !              mg.m3/l.ivl
   !     OSED   - amount of sediment fraction contained in outflow to an
   !              individual gate during interval, expressed as mg.ft3/l.ivl
   !              or mg.m3/l.ivl
   !     NEXITS - number of outflow gates from rchres
   !     RCHNO  - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     NUTID  - ???
   !     J      - ???
   !     RSNUTS - storage of inorganic nutrient on suspended sediment fraction
   !              at start of interval expressed in mg.ft3/l or mg.m3/l
   !     RBNUTS - storage of inorganic nutrient on bed sediment fraction
   !              at start of interval expressed in mg.ft3/l or mg.m3/l
   !     BNUT   - user-specified concentration of adsorbed inorganic nutrient
   !              on bed sediment fraction expressed in mg/mg
   !     ECNT   - ???
   !     SNUT   - concentration of adsorbed inorganic nutrient on suspended
   !              sediment fraction expressed in mg/mg
   !     DSNUT  - amount of inorganic nutrient entering or leaving the water
   !              column due to scour or depositon of a sediment fraction
   !              expressed in mg.ft3/l.ivl or mg.m3/l.ivl
   !     ROSNUT - amount of inorganic nutrient leaving the rchres due to
   !              outflow of sediment fraction, expressed in mg.ft3/l.ivl or
   !              mg.m3/l.ivl
   !     OSNUT  - amount of inorganic nutrient leaving the rchres through
   !              an individual gate due to outflow of sediment fraction,
   !              expressed as mg.ft3/l.ivl or mg.m3/l.ivl
   !     DATIM  - date and time

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(20) :: chstr
   CHARACTER(1), DIMENSION(20) :: chstr1
   REAL :: denom
   INTEGER :: i20, l, n, sclu, sgrp

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omstd, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i20 = 20
   sclu = 348
   IF (Depscr < 0.0) THEN
      !       there was sediment scour during the interval

      !       compute flux of nutrient mass into water column with scoured
      !       sediment fraction
      Dsnut = Bnut * Depscr

      !       calculate concentration in suspension-under these conditions,
      !       denominator should never be zero
      Snut = (Isnut + Rsnuts - Dsnut) / (Rsed + Rosed)
      Rosnut = Rosed * Snut

   ELSE
      !       there was deposition or no scour/deposition
      !       during the interval
      denom = Rsed + Depscr + Rosed

      IF ((abs(denom)) <= 1.0E-30) THEN
         !         there was no sediment in suspension during the interval
         Snut = -1.0E30
         Rosnut = 0.0
         Dsnut = 0.0

         !         fix sed-nut problem caused by very small sediment loads
         !         that are stored in wdm file as zero (due to wdm attribute tolr > 0.0
         !         when adsorbed nut load is not zero;
         !         changed comparison from 0.0 to 1.0e-3; this should not cause
         !         any mass balance errors since the condition is not likely
         !         to exist over a long period and will be insignificant compared to
         !         the total mass over a printout period; note that
         !         1.0e-3 mg*ft3/l is 0.028 mg (a very, very small mass)

         IF ((abs(Isnut)) > 1.0E-3 .OR. (abs(Rsnuts)) > 1.0E-3) THEN
            !           error-under these conditions these values should be zero

            CALL omstd(Datim)
            CALL omsti(Rchno)
            CALL omstr(Isnut)
            CALL omstr(Rsnuts)
            chstr = Nutid
            CALL omstc(i20, chstr1)
            CALL omsti(J)
            sgrp = 1
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecnt(1))
         END IF

      ELSE
         !         there was some suspended sediment during the interval

         !         calculate conc on suspended sed
         Snut = (Isnut + Rsnuts) / denom
         Rosnut = Rosed * Snut
         Dsnut = Depscr * Snut

         !           rchres ended up without any suspended sediment-revise
         !           value for snut, but values obtained for rosnut, and dsnut
         !           are still ok
         IF ((abs(Rsed)) <= 0.0) Snut = -1.0E30

      END IF

      !       calculate conditions on the bed

      IF ((abs(Bsed)) <= 0.0) THEN
         !         no bed sediments at end of interval

         IF ((abs(Dsnut)) > 0.0 .OR. (abs(Rbnuts)) > 0.0) THEN
            !           error-under this condition these values should be zero

            CALL omstd(Datim)
            CALL omsti(Rchno)
            CALL omstr(Dsnut)
            CALL omstr(Rbnuts)
            chstr = Nutid
            CALL omstc(i20, chstr1)
            CALL omsti(J)
            sgrp = 2
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecnt(2))
         END IF

         !         there is bed sediment at the end of the interval; bed
         !         concentration of nutrient is as defined by user
      END IF

   END IF

   IF (Nexits > 1) THEN
      !       compute outflow through each individual exit

      IF ((abs(Rosed)) <= 0.0) THEN
         !         all zero
         DO l = 1, 5
            Osnut(l) = 0.0
         END DO
      ELSE
         DO n = 1, Nexits
            Osnut(n) = Rosnut * Osed(n) / Rosed
         END DO
      END IF

   END IF

END SUBROUTINE advnut


!     4.2(3).7.2.3

SUBROUTINE ammion(Tw, Ph, Tam, Nh3, Nh4)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate ionization of ammonia to ammonium using empirical relationships
   !     developed by Loehr, 1973

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Ph
   REAL, INTENT(IN) :: Tam
   REAL, INTENT(INOUT) :: Nh3
   REAL, INTENT(OUT) :: Nh4

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TW     - water temperature in degrees c
   !     PH     - ph of water
   !     TAM    - total ammonia (nh3 + nh4) expressed as mg n/l
   !     NH3    - free or un-ionized ammonia expressed as mg nh3-n/l
   !     NH4    - ammonium (nh4) expressed as mg nh4-n/l

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: frac, phx, ratio, twx

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Tam >= 0.0) THEN
      !       tam is defined, compute fractions

      !       adjust very low or high values of water temperature to fit limits of dat
      !       used to develop empirical relationship
      IF (Tw < 5.0) THEN
         twx = 5.0
      ELSE
         twx = Tw
         IF (Tw > 35.0) twx = 35.0
      END IF

      IF (Ph < 4.0) THEN
         phx = 4.0
      ELSE
         phx = Ph
         IF (Ph > 10.0) phx = 10.0
      END IF

      !       compute ratio of ionization constant values for aqueous ammonia
      !       and water at current water temperatue
      ratio = (-3.39753 * log(0.02409 * twx)) * 10.0**(9.0)

      !       compute fraction of total ammonia that is un-ionized
      frac = 10.0**(phx) / (10.0**(phx) + ratio)

      !       update nh3 and nh4 state variables to account for ionization
      Nh3 = frac * Tam
      Nh4 = Tam - Nh3

   ELSE
      !       tam conc undefined
      Nh3 = -1.0E30
      Nh4 = -1.0E30
   END IF

END SUBROUTINE ammion


!     4.2(3).7.2.6

SUBROUTINE denit(Kno320, Tcden, Tw, Dox, Denoxt, No3, Denno3)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate amount of denitrification; denitrification does not
   !     take place if the DO concentration is above user-specified
   !     threshold DO value (DENOXT)

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Kno320
   REAL, INTENT(IN) :: Tcden
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Dox
   REAL, INTENT(IN) :: Denoxt
   REAL, INTENT(INOUT) :: No3
   REAL, INTENT(INOUT) :: Denno3

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KNO320 - unit denitrification rate of nitrate at 20 degrees c,
   !              expressed as /ivl
   !     TCDEN  - temperature correction coefficient for denitrification
   !     TW     - water temperature, degrees c
   !     DOX    - dissolved oxygen concentration expressed as mg/l
   !     DENOXT - threshold value for dissolved oxygen concentration
   !              above which denitrification does not occur
   !     NO3    - dissolved nitrate concentration expressed as mg/l
   !     DENNO3 - flux of nitrate denitrified to nitrogen gas expressed
   !              as mg n/l.ivl

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dox <= Denoxt) THEN
      !       calculate amount of no3 denitirified to nitrogen gas
      Denno3 = 0.0
      IF (No3 > 0.001) THEN
         Denno3 = Kno320 * (Tcden**(Tw - 20.0)) * No3
         No3 = No3 - Denno3

         IF (No3 < 0.001) THEN
            !           adjust amount of no3 denitrified so that no3 state variable
            !           is not a negative number; set no3 to a value of .001 mg/l
            Denno3 = Denno3 + No3 - 0.001
            No3 = 0.001
         END IF
      END IF

   ELSE
      !       denitrification does not occur; set amount of no3 denitrified
      !       to zero
      Denno3 = 0.0

   END IF

END SUBROUTINE denit


!     4.2(3).7.2.4.1

SUBROUTINE hcintp(Phval, Tw, Hcnh3)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate Henry's constant for ammonia based on pH and water
   !     temperature

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Phval
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(OUT) :: Hcnh3

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PHVAL  - ph of water column
   !     TW     - water temperature expressed in degrees c
   !     HCNH3  - henry's constant for ammonia, expressed as atm.m3/g.mol

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   REAL, DIMENSION(5), SAVE :: xhplus
   REAL, DIMENSION(4), SAVE :: xtw
   REAL, DIMENSION(4, 5), SAVE :: yhenc

   !  + + + LOCAL VARIABLES + + +
   REAL :: hcmf, hplus, twx
   INTEGER :: i, i4, i5, j
   REAL, DIMENSION(5) :: yhtmp
   REAL, DIMENSION(4) :: ytwtmp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA xtw/4.44, 15.56, 26.67, 37.78/
   DATA xhplus/1.0, 10.0, 100.0, 1000.0, 10000.0/
   DATA yhenc/0.000266, 0.000754, 0.00198, 0.00486, 0.00266, 0.00753, 0.0197, 0.0480, 0.0263, &
         & 0.0734, 0.186, 0.428, 0.238, 0.586, 1.20, 2.05, 1.2, 1.94, 2.65, 3.31/

   !  + + + EXTERNALS + + +
   EXTERNAL intrp1

   !     + + + LOCAL VARIABLE DEFINITIONS + + +
   !     XTW    - array of temperature values for which henry's constant values
   !              are available
   !     XHPLUS - array of modified hydrogen ion concentrations for which henry's
   !              constant values are available
   !     YHEMC  - two dimensional array of temperature- and ph-dependent
   !              henry's comnstant values

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     adjust very low or very high values of water temperature to fit limits
   !     of henry's contant data range
   IF (Tw < 4.44) THEN
      !       use low temperature range values for henry's constant (4.4 degrees c
      !       or 40 degrees f)
      twx = 4.44
   ELSE IF (Tw > 37.78) THEN
      !         use high temperature range values for henry's constant (37.78
      !         degrees c or 100 degrees f)
      twx = 37.78
   ELSE
      !         use unmodified water temperature value in interpolation
      twx = Tw
   END IF

   !     convert ph value to a modified version of hydrogen ion concentration
   !     because our interpolation routine cant seem to work with small numbers
   hplus = 10.0**(Phval) / 1.0E6

   !     adjust very low or very high values of hydrogen ion concentration to fit
   !     limits of henry's constant data range
   IF (hplus > 10000.0) THEN
      !       use low hydrogen ion concentration range values for henry's constant
      hplus = 10000.0
   ELSE IF (hplus < 1.0) THEN
      !         use high hydrogen ion concentration range values for henry's
      !         constant
      hplus = 1.0
      !         use unmodified hydrogen ion concentration value in interpolation
   END IF

   !     perform two-dimensional interpolation of henry's constant values to
   !     estimate henry's constant for water temperature and ph conditions
   !     in water column (based on p. 97 of numerical recipes)
   i4 = 4
   i5 = 5
   DO i = 1, 4
      DO j = 1, 5
         !         copy row into temporary storage
         yhtmp(j) = yhenc(i, j)
      END DO
      !       perform linear interpolation within row of values
      CALL intrp1(xhplus, yhtmp, i5, hplus, ytwtmp(i))
   END DO

   !     do final interpolation in remaining dimension
   CALL intrp1(xtw, ytwtmp, i4, twx, hcmf)

   !     convert henry's constant from molar fraction form to units of
   !     atm.m3/mole:  assume 1) dilute air and water solutions
   !                          2) ideal gas law
   !                          3  stp i.e., 1 atm total pressure
   !                          3) 1 gram water = 1 cm3

   !      xa(air)                        1
   !     --------- * -----------------------------------------
   !     xa(water)    (1.e+6 m3/g water)/(18.01 g/mole water)

   Hcnh3 = hcmf * (18.01 / 1.0E+6)

END SUBROUTINE hcintp


!     4.2(3).7.2.4.1.1

SUBROUTINE intrp1(Xarr, Yarr, Len, Xval, Yval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform one-dimensional interpolation of Henry's constant values
   !     for ammonia (based on p. 82 of Numerical Recipes)

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Xarr
   REAL, INTENT(IN) :: Yarr
   INTEGER, INTENT(IN) :: Len
   REAL, INTENT(IN) :: Xval
   REAL, INTENT(INOUT) :: Yval
   DIMENSION Xarr(Len), Yarr(Len)

   !  + + + ARGUMENT DEFINITIONS + + +
   !     XARR  - one-dimensional array of independent variable values for
   !             which dependent variable values are available in yarr
   !     YARR  - one-dimensional array of dependent variable values
   !     LEN   - number of elements in xarr and yarr (max = 10,
   !             or modify c,d below)
   !     XVAL  - value of independent variable for which a value of
   !             dependent variable is to be determined by interpolation
   !     YVAL  - interpolated value of dependent variable

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL, DIMENSION(10) :: c, d
   REAL :: den, dif, dift, dyval, ho, hp, w
   INTEGER :: i, j, ns

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ns = 1
   dif = abs(Xval - Xarr(1))
   !     find the index ns of the closest array entry
   DO i = 1, Len
      dift = abs(Xval - Xarr(i))
      IF (dift < dif) THEN
         ns = i
         dif = dift
      END IF
      !       initialize correction array values
      c(i) = Yarr(i)
      d(i) = Yarr(i)
   END DO

   !     select intial approximation of yval
   Yval = Yarr(ns)
   ns = ns - 1
   !     loop over the current values in correction value arrays (c & d)
   !     to update them
   DO j = 1, Len - 1
      DO i = 1, Len - j
         ho = Xarr(i) - Xval
         hp = Xarr(i + j) - Xval
         w = c(i + 1) - d(i)
         den = ho - hp
         den = w / den
         !         update correction array values
         d(i) = hp * den
         c(i) = ho * den
      END DO
      !       select correction to yval
      IF (2 * ns < Len - j) THEN
         dyval = c(ns + 1)
      ELSE
         dyval = d(ns)
         ns = ns - 1
      END IF

      !       compute yval
      Yval = Yval + dyval
   END DO

END SUBROUTINE intrp1


!     4.2(3).7.2.4

SUBROUTINE nh3vol(Expnvg, Expnvl, Korea, Wind, Delt60, Delts, Avdepm, Twkelv, Tw, Phval, Tam, &
      & Nh3vlt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     calculate ammonia volatilization using two-layer theory

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Expnvg
   REAL, INTENT(IN) :: Expnvl
   REAL, INTENT(IN) :: Korea
   REAL, INTENT(IN) :: Wind
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Delts
   REAL, INTENT(IN) :: Avdepm
   REAL, INTENT(IN) :: Twkelv
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Phval
   REAL, INTENT(INOUT) :: Tam
   REAL, INTENT(INOUT) :: Nh3vlt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     EXPNVG - exponent to gas film mass transfer equation for ammonia;
   !              default value is 1/2 as per mills
   !     EXPNVL - exponent to liquid film mass transfer equation for ammonia;
   !              default value is 2/3 as per thibodeaux
   !     KOREA  - oxygen transfer coefficient expressed in units of per
   !              interval
   !     WIND   - windspeed expressed as meters per interval
   !     DELT60 - conversion from units of per hour to units of per interval
   !     DELTS  - ???
   !     AVDEPM - average depth of water in reach expressed in meters
   !     TWKELV - water temperature expressed in degrees kelvin
   !     TW     - water temperature expressed in degrees c
   !     PHVAL  - ph of water column
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     NH3VLT - flux of ammonia out of reach due to volatilization, expressed
   !              in mg/l.ivl

   !     + + + LOCAL VARIABLES +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: chk, dokl, hcnh3, knvol, kr, krinv, nh3kg, nh3kl, windsp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hcintp

   !     + + + HISTORY + + +
   !     8/2004   BRB corrected divide by zero errors

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Tam > 0.0) THEN
      !       convert reaeration coefficient into units needed for computatuion
      !       of bulk liquid film gas transfer coefficient (cm/hr) based on
      !       average depth of water
      dokl = Korea * (Avdepm * 100.0) / Delt60

      !       compute bulk liquid film gas transfer coefficient for ammonia using
      !       equation 183 of mccutcheon; 1.8789 equals the ratio of oxygen
      !       molecule molecular weight to ammonia molecular weight
      nh3kl = dokl * (1.8789**(Expnvl / 2.0))

      !       convert wind speed from meters/ivl (wind) to meters/sec (windsp)
      windsp = Wind / Delts

      !       compute bulk gas film gas transfer coefficient (cm/hr) for ammonia
      !       using equation 184 of mccutcheon; the product of the expression
      !       (700.*windsp) is expressed in cm/hr; 1.0578 equals the ratio of water
      !       molecule molecular weight to ammonia molecular weight
      IF (windsp <= 0.0) windsp = 0.001
      nh3kg = 700.0 * windsp * (1.0578**(Expnvg / 2.0))

      !       compute henry's constant for ammonia as a function of temperature
      CALL hcintp(Phval, Tw, hcnh3)

      !       avoid divide by zero errors
      chk = nh3kl * hcnh3
      IF (chk > 0.0) THEN
         !         compute overall mass transfer coefficient for ammonia (kr) in cm/hr
         !         using equation 177 of mccutcheon; first calculate the inverse of kr
         !         (krinv); 8.21e-05 equals ideal gas constant value expressed as
         !         atm/degrees k mole
         krinv = (1.0 / nh3kl) + ((8.21E-05) * Twkelv) / (hcnh3 * nh3kg)
         kr = (1.0 / krinv)

         !         compute reach-specific gas transfer coefficient (units are /interval)
         knvol = (kr / (Avdepm * 100.0)) * Delt60
      ELSE
         !         korea or hcnh3 was zero (or less)
         knvol = 0.0
      END IF

      !       compute ammonia flux out of reach due to volatilization;  assumes
      !       that equilibrium concentration of ammonia is sufficiently small
      !       to be considered zero
      Nh3vlt = knvol * Tam
      IF (Nh3vlt >= Tam) THEN
         Nh3vlt = 0.99 * Tam
         Tam = 0.01 * Tam
      ELSE
         Tam = Tam - Nh3vlt
      END IF
   ELSE
      !       no ammonia present; hence, no volatilization occurs
      Nh3vlt = 0.0
   END IF

END SUBROUTINE nh3vol


!     4.2(3).7.2.5

SUBROUTINE nitrif(Ktam20, Tcnit, Tw, No2fg, Kno220, Tam, No2, No3, Dox, Dodemd, Tamnit, No2ntc, &
      & No3nit)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate amount of nitrification; nitrification does not
   !     take place if the DO concentration is less than 2.0 mg/l

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Ktam20
   REAL, INTENT(IN) :: Tcnit
   REAL, INTENT(IN) :: Tw
   INTEGER, INTENT(IN) :: No2fg
   REAL, INTENT(IN) :: Kno220
   REAL, INTENT(INOUT) :: Tam
   REAL, INTENT(INOUT) :: No2
   REAL, INTENT(INOUT) :: No3
   REAL, INTENT(INOUT) :: Dox
   REAL, INTENT(INOUT) :: Dodemd
   REAL, INTENT(INOUT) :: Tamnit
   REAL, INTENT(INOUT) :: No2ntc
   REAL, INTENT(INOUT) :: No3nit

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KTAM20 - ???
   !     TCNIT  - ???
   !     TW     - water temperature in degrees C
   !     NO2FG  - ???
   !     KNO220 - ???
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     NO2    - ???
   !     NO3    - dissolved nitrate concentration in mg/l
   !     DOX    - dissolved oxygen concentration in mg/l
   !     DODEMD - ???
   !     TAMNIT - ???
   !     NO2NTC - ???
   !     NO3NIT - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: no2nit, rho, rhoc2, rhoc3

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dox >= 2.0) THEN
      !       calculate amount of tam oxidized to no2; tamnit is
      !       expressed as mg tam-n/l
      Tamnit = 0.0
      IF (Tam > 0.001) THEN
         Tamnit = Ktam20 * (Tcnit**(Tw - 20.0)) * Tam
         Tam = Tam - Tamnit

         IF (Tam < 0.001) THEN
            !           adjust amount of tam oxidized so that tam state variable
            !           is not a negative number; set tam to a value of .001 mg/l
            Tamnit = Tamnit + Tam - 0.001
            Tam = 0.001
         END IF
      END IF

      IF (No2fg/=0) THEN
         !         calculate amount of no2 oxidized to no3; no2nit is
         !         expressed as mg no2-n/l
         no2nit = 0.0
         IF (No2 > 0.001) no2nit = Kno220 * (Tcnit**(Tw - 20.0)) * No2

         !         update no2 state variable to account for nitrification
         IF (no2nit <= 0.0) THEN
            No2 = No2 + Tamnit
         ELSE IF ((No2 + Tamnit - no2nit) <= 0.0) THEN
            no2nit = 0.9 * (No2 + Tamnit)
            No2 = 0.1 * (No2 + Tamnit)
         ELSE
            No2 = No2 + Tamnit - no2nit
         END IF
         No2ntc = Tamnit - no2nit

      ELSE
         !         no2 is not simulated; tam oxidized is fully oxidized to
         !         no3
         no2nit = Tamnit
         No2ntc = 0.0

      END IF

      !       update no3 state variable to account for nitrification
      !       and compute concentration flux of no3
      No3 = No3 + no2nit
      No3nit = no2nit

      !       find oxygen demand due to nitrification
      Dodemd = 3.22 * Tamnit + 1.11 * no2nit

      IF (Dox < Dodemd) THEN
         !         adjust nitrification demands on oxygen so that dox will
         !         not be zero;  routine proportionally reduces tam oxidation
         !         to no2 and no2 oxidation to no3

         rho = Dox / Dodemd
         IF (rho < 0.001) rho = 0.0
         rhoc3 = (1.0 - rho) * Tamnit
         rhoc2 = (1.0 - rho) * no2nit
         Tam = Tam + rhoc3
         IF (No2fg/=0) No2 = No2 - rhoc3 + rhoc2
         No3 = No3 - rhoc2
         Dodemd = Dox
         Dox = 0.0
         Tamnit = Tamnit - rhoc3
         no2nit = no2nit - rhoc2
         No3nit = No3nit - rhoc2
         IF (No2fg/=0) No2ntc = No2ntc - rhoc3 + rhoc2

      ELSE
         !         projected do value is acceptable
         Dox = Dox - Dodemd
      END IF

   ELSE
      !       nitrification does not occur; set amounts of tam and no2
      !       oxidized to zero
      Tamnit = 0.0
      no2nit = 0.0
      Dodemd = 0.0
      No2ntc = 0.0
      No3nit = 0.0

   END IF

END SUBROUTINE nitrif


!     4.2(3).10.1.7

SUBROUTINE nutacc(Frmrow, Torow)
   USE hspf_scratch_crhnu, ONLY: &
         adnhfg, &
         adpofg, &
         nexits, &
         no2fg, &
         nucf1, &
         nucf10, &
         nucf11, &
         nucf12, &
         nucf2, &
         nucf3, &
         nucf4, &
         nucf5, &
         nucf6, &
         nucf7, &
         nucf8, &
         nucf9, &
         nuif1, &
         nuif2, &
         po4fg, &
         tamfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes in subroutine group nutrx for printout

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NUTRX2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i4, i6, i7, i8

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   i6 = 6
   i7 = 7
   i8 = 8

   !     no3
   NUif1(1, Torow) = NUif1(1, Torow) + NUif1(1, Frmrow)
   NUcf1(1, Torow) = NUcf1(1, Torow) + NUcf1(1, Frmrow)
   NUcf11(1, Torow) = NUcf11(1, Torow) + NUcf11(1, Frmrow)
   NUcf12(1, Torow) = NUcf12(1, Torow) + NUcf12(1, Frmrow)

   CALL accvec(i7, NUcf4(1, Frmrow), NUcf4(1, Torow))

   IF (NExits > 1) CALL accvec(NExits, NUcf9(1, 1, Frmrow), NUcf9(1, 1, Torow))

   !     tam
   IF (TAmfg == 1) THEN
      NUif1(2, Torow) = NUif1(2, Torow) + NUif1(2, Frmrow)
      NUcf1(2, Torow) = NUcf1(2, Torow) + NUcf1(2, Frmrow)
      NUcf11(2, Torow) = NUcf11(2, Torow) + NUcf11(2, Frmrow)
      NUcf12(2, Torow) = NUcf12(2, Torow) + NUcf12(2, Frmrow)

      CALL accvec(i8, NUcf5(1, Frmrow), NUcf5(1, Torow))

      IF (ADnhfg == 1) THEN
         CALL accvec(i4, NUif2(1, 1, Frmrow), NUif2(1, 1, Torow))
         CALL accvec(i4, NUcf2(1, 1, Frmrow), NUcf2(1, 1, Torow))
         CALL accvec(i4, NUcf3(1, 1, Frmrow), NUcf3(1, 1, Torow))
         CALL accvec(i4, NUcf8(1, 1, Frmrow), NUcf8(1, 1, Torow))
      END IF

      IF (NExits > 1) THEN
         CALL accvec(NExits, NUcf9(1, 2, Frmrow), NUcf9(1, 2, Torow))

         IF (ADnhfg == 1) THEN
            DO i = 1, 4
               CALL accvec(NExits, NUcf10(1, i, 1, Frmrow), NUcf10(1, i, 1, Torow))
            END DO
         END IF
      END IF
   END IF

   !     no2
   IF (NO2fg == 1) THEN
      NUif1(3, Torow) = NUif1(3, Torow) + NUif1(3, Frmrow)
      NUcf1(3, Torow) = NUcf1(3, Torow) + NUcf1(3, Frmrow)
      NUcf6(1, Torow) = NUcf6(1, Torow) + NUcf6(1, Frmrow)

      IF (NExits > 1) CALL accvec(NExits, NUcf9(1, 3, Frmrow), NUcf9(1, 3, Torow))

   END IF

   !     po4
   IF (PO4fg == 1) THEN
      NUif1(4, Torow) = NUif1(4, Torow) + NUif1(4, Frmrow)
      NUcf1(4, Torow) = NUcf1(4, Torow) + NUcf1(4, Frmrow)
      NUcf11(3, Torow) = NUcf11(3, Torow) + NUcf11(3, Frmrow)
      NUcf12(3, Torow) = NUcf12(3, Torow) + NUcf12(3, Frmrow)

      CALL accvec(i6, NUcf7(1, Frmrow), NUcf7(1, Torow))

      IF (ADpofg == 1) THEN
         CALL accvec(i4, NUif2(1, 2, Frmrow), NUif2(1, 2, Torow))
         CALL accvec(i4, NUcf2(1, 2, Frmrow), NUcf2(1, 2, Torow))
         CALL accvec(i4, NUcf3(1, 2, Frmrow), NUcf3(1, 2, Torow))
         CALL accvec(i4, NUcf8(1, 2, Frmrow), NUcf8(1, 2, Torow))
      END IF

      IF (NExits > 1) THEN
         CALL accvec(NExits, NUcf9(1, 4, Frmrow), NUcf9(1, 4, Torow))

         IF (ADpofg == 1) THEN
            DO i = 1, 4
               CALL accvec(NExits, NUcf10(1, i, 2, Frmrow), NUcf10(1, i, 2, Torow))
            END DO
         END IF
      END IF

   END IF

END SUBROUTINE nutacc


!     4.2(3).10.2.7

SUBROUTINE nutprt(Lev, Printu, Facta, Factb, Fluxid, Unitfg, Binu)
   USE hspf_scratch_crhnu, ONLY: &
         adnhfg, &
         adpofg, &
         bflag, &
         datim, &
         dnust, &
         dnust2, &
         messu, &
         msgfl, &
         nexits, &
         no2fg, &
         nuadfg, &
         nucf1, &
         nucf10, &
         nucf11, &
         nucf12, &
         nucf2, &
         nucf3, &
         nucf4, &
         nucf5, &
         nucf6, &
         nucf7, &
         nucf8, &
         nucf9, &
         nuif1, &
         nuif2, &
         nust, &
         nuwcnt, &
         pflag, &
         po4fg, &
         rchno, &
         rsnh4, &
         rspo4, &
         snh4, &
         spo4, &
         tamfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units,
   !     and print out results

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   REAL, INTENT(IN) :: Facta
   REAL, INTENT(IN) :: Factb
   CHARACTER(4), INTENT(IN) :: Fluxid
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(INOUT) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     FACTA  - ???
   !     FACTB  - ???
   !     FLUXID - ???
   !     UNITFG - output units   1-english, 2-metric
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NUTRX2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !     note: local arrays have same dimensions as corresponding arrays in
   !     Osv, except for dropping of dimension lev, where applicable

   INTEGER :: acnt, i, i0, i1, i2, i3, i4, i5, i6, i7, ix, j, jlen, k, n, padfg
   REAL, DIMENSION(106 + NExits * 12) :: aprint
   CHARACTER(32), DIMENSION(4) :: ccflx2, ccflx3, ccflx8, ccfx10, cisflx, crsnh4, crspo4
   CHARACTER(32), DIMENSION(6) :: ccflx4
   CHARACTER(32), DIMENSION(7) :: ccflx5
   CHARACTER(32), DIMENSION(5) :: ccflx7
   CHARACTER(256), DIMENSION(106 + NExits * 12) :: chead
   INTEGER, DIMENSION(106 + NExits * 12) :: clen
   CHARACTER(32), DIMENSION(3) :: crtam, csnh4, cspo4
   CHARACTER(1), DIMENSION(2) :: cstr
   INTEGER, DIMENSION(5) :: exdat
   REAL :: no2dif, no2in, no3dif, no3in, pcflx6, po4dif, po4in, prno2, prno2s, prno3, prno3s, &
         & prpo4, prpo4s, prpo4t, prtams, prtamt, ptiflx, tamdif, tamin, tcflx4, tcflx5, tcflx7, &
         & totin, totout
   REAL, DIMENSION(3) :: padtot, pcfx11, pcfx12, prtam, psnh4, pspo4
   REAL, DIMENSION(4) :: pcflx1, piflx, prsnh4, prspo4
   REAL, DIMENSION(4, 2) :: pcflx2, pcflx3, pcflx8, pisflx
   REAL, DIMENSION(6) :: pcflx4
   REAL, DIMENSION(7) :: pcflx5
   REAL, DIMENSION(5) :: pcflx7
   REAL, DIMENSION(5, 4) :: pcflx9
   REAL, DIMENSION(5, 4, 2) :: pcfx10
   CHARACTER(32) :: unitid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL balchk, binhed, binrec, exdate, intchr, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i5 = 5
   i6 = 6
   i7 = 7

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   csnh4(1) = "NH4CONC-SUSPSAND"
   csnh4(2) = "NH4CONC-SUSPSILT"
   csnh4(3) = "NH4CONC-SUSPCLAY"
   crtam(1) = "TAM-STORDIS"
   crtam(2) = "NH4-STORDIS"
   crtam(3) = "NH3-STORDIS"
   crsnh4(1) = "NH4-STORPART-SUSPSAND"
   crsnh4(2) = "NH4-STORPART-SUSPSILT"
   crsnh4(3) = "NH4-STORPART-SUSPCLAY"
   crsnh4(4) = "NH4-STORPART-SUSPTOT"
   cisflx(1) = "-INPART-SAND"
   cisflx(2) = "-INPART-SILT"
   cisflx(3) = "-INPART-CLAY"
   cisflx(4) = "-INPART-TOT"
   ccflx8(1) = "-ADSDES-SAND"
   ccflx8(2) = "-ADSDES-SILT"
   ccflx8(3) = "-ADSDES-CLAY"
   ccflx8(4) = "-ADSDES-TOT"
   ccflx3(1) = "-SCOURDEP-SAND"
   ccflx3(2) = "-SCOURDEP-SILT"
   ccflx3(3) = "-SCOURDEP-CLAY"
   ccflx3(4) = "-SCOURDEP-TOT"
   ccflx5(1) = "TAM-PROCFLUX-NITR"
   ccflx5(2) = "TAM-PROCFLUX-VOLAT"
   ccflx5(3) = "TAM-PROCFLUX-BENTHAL"
   ccflx5(4) = "TAM-PROCFLUX-BODDEC"
   ccflx5(5) = "TAM-PROCFLUX-PHYTO"
   ccflx5(6) = "TAM-PROCFLUX-ZOO"
   ccflx5(7) = "TAM-PROCFLUX-BENTHIC"
   ccflx2(1) = "-OUTPART-SAND"
   ccflx2(2) = "-OUTPART-SILT"
   ccflx2(3) = "-OUTPART-CLAY"
   ccflx2(4) = "-OUTPART-TOT"
   ccfx10(1) = "-OUTPART-SAND-EXIT"
   ccfx10(2) = "-OUTPART-SILT-EXIT"
   ccfx10(3) = "-OUTPART-CLAY-EXIT"
   ccfx10(4) = "-OUTPART-TOT-EXIT"
   ccflx4(1) = "NO3-PROCFLUX-NITR"
   ccflx4(2) = "NO3-PROCFLUX-DENITR"
   ccflx4(3) = "NO3-PROCFLUX-BODDEC"
   ccflx4(4) = "NO3-PROCFLUX-PHYTO"
   ccflx4(5) = "NO3-PROCFLUX-ZOO"
   ccflx4(6) = "NO3-PROCFLUX-BENTHIC"
   cspo4(1) = "PO4-CONC-SUSPSAND"
   cspo4(2) = "PO4-CONC-SUSPSILT"
   cspo4(3) = "PO4-CONC-SUSPCLAY"
   crspo4(1) = "PO4-STORPART-SUSPSAND"
   crspo4(2) = "PO4-STORPART-SUSPSILT"
   crspo4(3) = "PO4-STORPART-SUSPCLAY"
   crspo4(4) = "PO4-STORPART-SUSPTOT"
   ccflx7(1) = "PO4-PROCFLUX-BENTHAL"
   ccflx7(2) = "PO4-PROCFLUX-BODDEC"
   ccflx7(3) = "PO4-PROCFLUX-PHYTO"
   ccflx7(4) = "PO4-PROCFLUX-ZOO"
   ccflx7(5) = "PO4-PROCFLUX-BENTHIC"

   tcflx4 = 0.0
   tcflx5 = 0.0
   tcflx7 = 0.0
   DO i = 1, 4
      DO j = 1, 2
         pisflx(i, j) = 0.0
         pcflx2(i, j) = 0.0
         pcflx3(i, j) = 0.0
         pcflx8(i, j) = 0.0
      END DO
   END DO
   DO i = 1, 3
      padtot(i) = 0.0
   END DO
   IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
      WRITE(unitid, 99035) Fluxid(1:3)
      99035 FORMAT(5X, a3)
   END IF

   padfg = 0
   DO i = 1, 3
      j = (i - 1) * 2 + 1
      IF ((NUadfg(j)/=0) .OR. (NUadfg(j + 1)/=0)) padfg = 1
   END DO

   IF (padfg == 1) THEN
      !       compute atmospheric deposition fluxes as applicable
      DO i = 1, 3
         j = (i - 1) * 2 + 1
         IF (NUadfg(j)/=0) THEN
            pcfx11(i) = NUcf11(i, Lev) * Facta
         ELSE
            pcfx11(i) = 0.0
         END IF
         IF (NUadfg(j + 1)/=0) THEN
            pcfx12(i) = NUcf12(i, Lev) * Facta
         ELSE
            pcfx12(i) = 0.0
         END IF
         padtot(i) = pcfx11(i) + pcfx12(i)
      END DO
   END IF

   !     convert variables to external units

   !     no3
   !     nitrate inflow flux
   piflx(1) = NUif1(1, Lev) * Facta

   !     nitrate computed fluxes
   pcflx1(1) = NUcf1(1, Lev) * Facta
   CALL trnvec(i6, NUcf4(1, Lev), Facta, Factb, pcflx4)
   DO j = 1, 6
      tcflx4 = tcflx4 + pcflx4(j)
   END DO

   !     storage
   prno3 = NUst(1, 1) * Facta
   prno3s = NUst(1, Lev) * Facta

   IF (NExits > 1) CALL trnvec(NExits, NUcf9(1, 1, Lev), Facta, Factb, pcflx9(1, 1))

   !     tam
   IF (TAmfg == 1) THEN
      !       total dissolved ammonia inflow flux
      piflx(2) = NUif1(2, Lev) * Facta

      IF (ADnhfg == 1) THEN
         !         adsorbed concentrations
         DO i = 1, 3
            psnh4(i) = SNh4(i) * 1.0E6
         END DO

         !         inflow of nh4 on sediment
         CALL trnvec(i4, NUif2(1, 1, Lev), Facta, Factb, pisflx(1, 1))

         !         adsorption/desorption fluxes between nh4 and sediment
         CALL trnvec(i4, NUcf8(1, 1, Lev), Facta, Factb, pcflx8(1, 1))

         !         deposition/scour fluxes of nh4
         CALL trnvec(i4, NUcf3(1, 1, Lev), Facta, Factb, pcflx3(1, 1))

         !         computed outflows of adsorbed nh4
         CALL trnvec(i4, NUcf2(1, 1, Lev), Facta, Factb, pcflx2(1, 1))

      END IF

      !       computed total outflow flux for dissolved tam
      pcflx1(2) = NUcf1(2, Lev) * Facta

      !       computed tam fluxes for other gains and losses
      CALL trnvec(i7, NUcf5(1, Lev), Facta, Factb, pcflx5)
      DO j = 1, 7
         tcflx5 = tcflx5 + pcflx5(j)
      END DO

      !       dissolved storage
      prtam(1) = DNust2(2) * Facta
      prtam(2) = DNust2(5) * Facta
      prtam(3) = DNust2(6) * Facta

      !       total storage for mass balance calculation
      prtamt = NUst(2, 1) * Facta
      prtams = NUst(2, Lev) * Facta

      !       adsorbed storage
      DO j = 1, 4
         IF (ADnhfg == 1) THEN
            prsnh4(j) = RSnh4(j) * Facta
         ELSE
            prsnh4(j) = 0.0
         END IF
      END DO

      IF (NExits > 1) THEN
         CALL trnvec(NExits, NUcf9(1, 2, Lev), Facta, Factb, pcflx9(1, 2))
         IF (ADnhfg/=0) THEN
            DO j = 1, 4
               CALL trnvec(NExits, NUcf10(1, j, 1, Lev), Facta, Factb, pcfx10(1, j, 1))
            END DO
         END IF
      END IF
   END IF

   !     no2
   IF (NO2fg == 1) THEN
      !       nitrite inflow flux
      piflx(3) = NUif1(3, Lev) * Facta

      !       nitrite computed fluxes
      pcflx1(3) = NUcf1(3, Lev) * Facta
      pcflx6 = NUcf6(1, Lev) * Facta

      !       storage
      prno2 = NUst(3, 1) * Facta
      prno2s = NUst(3, Lev) * Facta

      IF (NExits > 1) CALL trnvec(NExits, NUcf9(1, 3, Lev), Facta, Factb, pcflx9(1, 3))
   END IF

   !     po4
   IF (PO4fg == 1) THEN
      !       dissolved ortho-phosphorus inflow flux
      piflx(4) = NUif1(4, Lev) * Facta

      IF (ADpofg == 1) THEN
         !         adsorbed concentrations
         DO i = 1, 3
            pspo4(i) = SPo4(i) * 1.0E6
         END DO

         !         inflow of phosphate on sediment
         CALL trnvec(i4, NUif2(1, 2, Lev), Facta, Factb, pisflx(1, 2))

         !         adsorption/desorption fluxes between po4 and sediment
         CALL trnvec(i4, NUcf8(1, 2, Lev), Facta, Factb, pcflx8(1, 2))

         !         deposition/scour fluxes of po4
         CALL trnvec(i4, NUcf3(1, 2, Lev), Facta, Factb, pcflx3(1, 2))

         !         computed outflows of adsorbed po4
         CALL trnvec(i4, NUcf2(1, 2, Lev), Facta, Factb, pcflx2(1, 2))

      END IF

      !       ortho-phosphorus total outflow flux
      pcflx1(4) = NUcf1(4, Lev) * Facta

      !       ortho-phosphorus computed fluxes from other gains and losses
      CALL trnvec(i5, NUcf7(1, Lev), Facta, Factb, pcflx7)
      DO j = 1, 5
         tcflx7 = tcflx7 + pcflx7(j)
      END DO

      !       dissolved storage
      prpo4 = DNust2(4) * Facta

      !       total storage for mass balance calculation
      prpo4t = NUst(4, 1) * Facta
      prpo4s = NUst(4, Lev) * Facta

      !       adsorbed storage
      DO j = 1, 4
         IF (ADpofg == 1) THEN
            prspo4(j) = RSpo4(j) * Facta
         ELSE
            prspo4(j) = 0.0
         END IF
      END DO

      IF (NExits > 1) THEN
         CALL trnvec(NExits, NUcf9(1, 4, Lev), Facta, Factb, pcflx9(1, 4))
         IF (ADpofg/=0) THEN
            DO j = 1, 4
               CALL trnvec(NExits, NUcf10(1, j, 2, Lev), Facta, Factb, pcfx10(1, j, 2))
            END DO
         END IF
      END IF
   END IF

   !     do printout on unit printu
   IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** NUTRX ***")
   END IF
   IF (TAmfg == 1) THEN

      !       ammonia printout

      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99002)
         99002 FORMAT(/, "   TOTAL AMMONIA(TAM-N)")
         WRITE(Printu, 99003)
         99003 FORMAT(/, "   STATE VARIABLES", 28X, "TAM", 7X, "NH4", 7X, "NH3")
         WRITE(Printu, 99004) DNust(2), DNust(5), DNust(6)
         99004 FORMAT("     DISSOLVED CONCENTRATION", 2X, "(MG/L)", 5X, 1PE10.3, 2X, 1PE10.3, 2X, &
               & 1PE10.3)

         IF (ADnhfg == 1) THEN
            WRITE(Printu, 99005)
            99005 FORMAT(/, "     CONCENTRATION OF NH4 ASSOCIATED", 5X, &
                  &"SUSP. SAND  SUSP. SILT  SUSP. CLAY")
            WRITE(Printu, 99006)(psnh4(j), j = 1, 3)
         END IF

         WRITE(Printu, 99007) Fluxid, prtam
         99007 FORMAT(/, "     DISSOLVED STORAGE", 2X, "(", a3, ")", 12X, 1PE10.3, 2X, 1PE10.3, 2X,&
               & 1PE10.3)

         IF (ADnhfg == 1) THEN
            WRITE(Printu, 99008)
            99008 FORMAT(/, "     STORAGE ON SUSPENDED", 18X, "ON SAND", &
                  &"     ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99009) Fluxid, prsnh4
            WRITE(Printu, 99010) Fluxid, prtamt
         END IF

         WRITE(Printu, 99011) Fluxid
         IF (padfg == 0) THEN
            WRITE(Printu, 99012) piflx(2)
            99012 FORMAT("     INFLOW OF DISSOLVED TAM", 13X, 1PE10.3)
         ELSE
            WRITE(Printu, 99013)
            99013 FORMAT("     INFLOW OF DISSOLVED TAM", 3X, "<---ATMOSPHERIC", &
                  &" DEPOSITION--->     OTHER")
            WRITE(Printu, 99014)
            WRITE(Printu, 99015)
            99015 FORMAT(32X, "NUADDR(2) NUADWT(2)   ATM DEP      ITAM")
            WRITE(Printu, 99016) pcfx11(2), pcfx12(2), padtot(2), piflx(2)
         END IF

         IF (ADnhfg == 1) THEN
            WRITE(Printu, 99017)
            99017 FORMAT(/, "     INFLOW OF NH4 ON SEDIMENT", 11X, "   ON SAND", &
                  &"     ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99018)(pisflx(j, 1), j = 1, 4)
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = DNust(2)
         chead(acnt) = "TAM-CONCDIS"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = DNust(5)
         chead(acnt) = "NH4-CONCDIS"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = DNust(6)
         chead(acnt) = "NH3-CONCDIS"
         clen(acnt) = len_trim(chead(acnt))
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = psnh4(i)
            chead(acnt) = csnh4(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = prtam(i)
            chead(acnt) = crtam(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         IF (ADnhfg == 1) THEN
            DO i = 1, 4
               acnt = acnt + 1
               aprint(acnt) = prsnh4(i)
               chead(acnt) = crsnh4(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            acnt = acnt + 1
            aprint(acnt) = prtamt
            chead(acnt) = "TAM-STOR"
            clen(acnt) = len_trim(chead(acnt))
         END IF
         IF (padfg == 0) THEN
            acnt = acnt + 1
            aprint(acnt) = piflx(2)
            chead(acnt) = "TAM-INDIS"
            clen(acnt) = len_trim(chead(acnt))
         ELSE
            acnt = acnt + 1
            aprint(acnt) = pcfx11(2)
            chead(acnt) = "TAM-ATMDEPDRY"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcfx12(2)
            chead(acnt) = "TAM-ATMDEPWET"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = padtot(2)
            chead(acnt) = "TAM-ATMDEPTOT"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = piflx(2)
            chead(acnt) = "TAM-INDIS"
            clen(acnt) = len_trim(chead(acnt))
         END IF
         IF (ADnhfg == 1) THEN
            DO i = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pisflx(i, 1)
               chead(acnt) = "NH4" // cisflx(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF

      !       calculate and print total inflow of tam

      totin = padtot(2) + piflx(2) + pisflx(4, 1)
      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99019) totin
         99019 FORMAT(/, "     TOTAL INFLOW OF TAM", 17X, 1PE10.3)

         IF (ADnhfg == 1) THEN
            WRITE(Printu, 99020)
            99020 FORMAT(/, "     ADSORPTION/DESORPTION OF NH4", 8X, "SUSP. SAND  ", &
                  &"SUSP. SILT  SUSP. CLAY       TOTAL")
            WRITE(Printu, 99021)(pcflx8(j, 1), j = 1, 4)
            WRITE(Printu, 99022)
            99022 FORMAT(/, "     DEPOSITION/SCOUR OF NH4", 13X, "   ON SAND     ", &
                  &"ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99023)(pcflx3(j, 1), j = 1, 4)
         END IF

         !         print other gains/losses of tam

         WRITE(Printu, 99024)
         99024 FORMAT(/, 42X, "  NITRIF-    VOLATIL-     BENTHAL", &
               &"   BOD DECAY  PHYTOPLANK   ZOOPLANK.  BENTH.ALG.")
         WRITE(Printu, 99025)
         99025 FORMAT("     OTHER GAINS/LOSSES", 11X, "TOTAL     ICATION", &
               &"     IZATION     RELEASE            ", "      GROWTH       DEATH      GROWTH")
         WRITE(Printu, 99026) tcflx5, (pcflx5(j), j = 1, 7)

         WRITE(Printu, 99027) pcflx1(2)
         99027 FORMAT(/, "     TOTAL OUTFLOW OF DISSOLVED TAM", 6X, 1PE10.3)

         IF (ADnhfg == 1) THEN
            WRITE(Printu, 99028)
            99028 FORMAT(/, "     TOTAL OUTFLOW OF NH4 ON SEDIMENT", 4X, &
                  &"   ON SAND     ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99029)(pcflx2(j, 1), j = 1, 4)
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = totin
         chead(acnt) = "TAM-INTOT"
         clen(acnt) = len_trim(chead(acnt))
         IF (ADnhfg == 1) THEN
            DO i = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pcflx8(i, 1)
               chead(acnt) = "TAM" // ccflx8(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            DO i = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pcflx3(i, 1)
               chead(acnt) = "TAM" // ccflx3(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
         acnt = acnt + 1
         aprint(acnt) = tcflx5
         chead(acnt) = "TAM-PROCFLUX-TOT"
         clen(acnt) = len_trim(chead(acnt))
         DO i = 1, 7
            acnt = acnt + 1
            aprint(acnt) = pcflx5(i)
            chead(acnt) = ccflx5(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = pcflx1(2)
         chead(acnt) = "TAM-OUTDIS"
         clen(acnt) = len_trim(chead(acnt))
         IF (ADnhfg == 1) THEN
            DO i = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pcflx2(i, 1)
               chead(acnt) = "TAM" // ccflx2(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF

      !       calculate and print total outflow of tam

      totout = pcflx1(2) + pcflx2(4, 1)
      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99030) totout

         IF (NExits > 1) THEN
            WRITE(Printu, 99031)
            99031 FORMAT(/, "     DISSOLVED TAM OUTFLOW FOR EACH EXIT")
            DO n = 1, NExits
               WRITE(Printu, 99032) n, pcflx9(n, 2)
            END DO

            IF (ADnhfg == 1) THEN
               WRITE(Printu, 99033)
               99033 FORMAT(/, "     NH4 OUTFLOW ON SEDIMENT FOR EACH EXIT", &
                     &"  ON SAND     ON SILT     ON CLAY       TOTAL")
               DO n = 1, NExits
                  WRITE(Printu, 99034) n, (pcfx10(n, k, 1), k = 1, 4)
               END DO
            END IF
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = totout
         chead(acnt) = "TAM-OUTTOT"
         clen(acnt) = len_trim(chead(acnt))
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = pcflx9(i, 2)
            chead(acnt) = "TAM-OUTDIS-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
            IF (ADnhfg == 1) THEN
               DO j = 1, 4
                  acnt = acnt + 1
                  aprint(acnt) = pcfx10(i, j, 1)
                  chead(acnt) = "TAM" // ccfx10(j)
                  DO ix = 1, jlen
                     chead(acnt) = trim(chead(acnt)) // cstr(ix)
                  END DO
                  clen(acnt) = len_trim(chead(acnt))
               END DO
            END IF
         END DO
      END IF

      !       material balance
      tamin = padtot(2) + piflx(2) + pisflx(4, 1) - pcflx3(4, 1) + pcflx5(3) + pcflx5(4) &
            & + pcflx5(6)
      tamdif = tamin + pcflx5(1) + pcflx5(2) + pcflx5(5) + pcflx5(7) - pcflx1(2) - pcflx2(4, 1)
      CALL balchk(i3, RChno, DAtim, MEssu, Printu, MSgfl, prtams, prtamt, tamin, tamdif, unitid, &
            & i1, NUwcnt(1))
   END IF

   IF (NO2fg == 1) THEN

      !       nitrite printout

      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99036)
         99036 FORMAT(/, 3X, "NITRITE(NO2-N)")
         WRITE(Printu, 99037)
         WRITE(Printu, 99038) DNust(3)
         WRITE(Printu, 99039) Fluxid, prno2
         WRITE(Printu, 99011) Fluxid
         WRITE(Printu, 99040) piflx(3)
         WRITE(Printu, 99043)
         99043 FORMAT(/, 44X, "NITRIF-")
         WRITE(Printu, 99044)
         99044 FORMAT(5X, "OTHER GAINS/LOSSES", 11X, "TOTAL     ICATION")
         WRITE(Printu, 99026) pcflx6, pcflx6

         IF (NExits > 1) THEN
            WRITE(Printu, 99045)(n, n = 1, NExits)
            WRITE(Printu, 99046) pcflx1(3), (pcflx9(n, 3), n = 1, NExits)
         ELSE
            WRITE(Printu, 99047) pcflx1(3)
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = DNust(3)
         chead(acnt) = "NO2-CONCDIS"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = prno2
         chead(acnt) = "NO2-STOR"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = piflx(3)
         chead(acnt) = "NO2-INTOT"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx6
         chead(acnt) = "NO2-PROCFLUX-TOT"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx6
         chead(acnt) = "NO2-PROCFLUX-NIT"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcflx1(3)
         chead(acnt) = "NO2-OUTTOT"
         clen(acnt) = len_trim(chead(acnt))
         IF (NExits > 1) THEN
            DO i = 1, NExits
               CALL intchr(i, i2, i1, jlen, cstr)
               acnt = acnt + 1
               aprint(acnt) = pcflx9(i, 3)
               chead(acnt) = "NO2-OUTDIS-EXIT"
               DO ix = 1, jlen
                  chead(acnt) = trim(chead(acnt)) // cstr(ix)
               END DO
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF

      !       material balance

      !thj    NO2IN = PIFLX(3)
      !thj    NO2DIF= NO2IN+ PCFLX6- PCFLX1(3)
      !thj    net nitrification can dominate the nitrite balance.  this
      !thj    can cause problems with false balance check errors when
      !thj    initial storage plus inflow is very small relative to
      !thj    a positive net nitrification.  this type of change may
      !thj    be appropriate for other net fluxes (i.e. may be + or -)
      !thj    in other parts of the program, although unless that flux
      !thj    can dominate, it is not likely to cause problems.

      IF (pcflx6 >= 0.0) THEN
         !         net nitrification is positive - count as inflow
         no2in = piflx(3) + pcflx6
         no2dif = no2in - pcflx1(3)
      ELSE
         !         net nitrification is negative - count as outflow
         no2in = piflx(3)
         no2dif = no2in + pcflx6 - pcflx1(3)
      END IF

      !brb    if none of the NO2 quantities are larger than E-10, set balance check inputs to 0.0
      !brb    this gets rid of meaningless balance check errors for some situations
      IF ((prno2s + prno2 + no2in + abs(no2dif)) < 1.0E-10) THEN
         prno2s = 0.0
         prno2 = 0.0
         no2in = 0.0
         no2dif = 0.0
      END IF

      CALL balchk(i3, RChno, DAtim, MEssu, Printu, MSgfl, prno2s, prno2, no2in, no2dif, unitid, &
            & i1, NUwcnt(1))

   END IF

   !     nitrate printout

   IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
      WRITE(Printu, 99048)
      99048 FORMAT(/, 3X, "NITRATE(NO3-N)")
      WRITE(Printu, 99037)
      WRITE(Printu, 99038) DNust(1)
      WRITE(Printu, 99039) Fluxid, prno3
      WRITE(Printu, 99011) Fluxid
      IF (padfg == 0) THEN
         WRITE(Printu, 99040) piflx(1)
      ELSE
         WRITE(Printu, 99041)
         99041 FORMAT(5X, "INFLOW OF NITRATE", 9X, "<---ATMOSPHERIC", &
               &" DEPOSITION--->     OTHER     TOTAL")
         WRITE(Printu, 99014)
         WRITE(Printu, 99042)
         99042 FORMAT(32X, "NUADDR(1) NUADWT(1)   ATM DEP      INO3", "    INFLOW")
         ptiflx = padtot(1) + piflx(1)
         WRITE(Printu, 99016) pcfx11(1), pcfx12(1), padtot(1), piflx(1), ptiflx
      END IF
      WRITE(Printu, 99049)
      99049 FORMAT(/, 44X, "NITRIF-   DENITRIF-   BOD DECAY", &
            "  PHYTOPLANK   ZOOPLANK.  BENTH.ALG.")
      WRITE(Printu, 99050)
      99050 FORMAT(5X, "OTHER GAINS/LOSSES", 11X, "TOTAL     ICATION", &
            &"     ICATION                  GROWTH", "       DEATH      GROWTH")
      WRITE(Printu, 99026) tcflx4, (pcflx4(j), j = 1, 6)

      IF (NExits > 1) THEN
         WRITE(Printu, 99045)(n, n = 1, NExits)
         WRITE(Printu, 99046) pcflx1(1), (pcflx9(n, 1), n = 1, NExits)
      ELSE
         WRITE(Printu, 99047) pcflx1(1)
      END IF
   END IF
   IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = DNust(1)
      chead(acnt) = "NO3-CONCDIS"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = prno3
      chead(acnt) = "NO3-STOR"
      clen(acnt) = len_trim(chead(acnt))
      IF (padfg == 0) THEN
         acnt = acnt + 1
         aprint(acnt) = piflx(1)
         chead(acnt) = "NO3-INTOT"
         clen(acnt) = len_trim(chead(acnt))
      ELSE
         ptiflx = padtot(1) + piflx(1)
         acnt = acnt + 1
         aprint(acnt) = pcfx11(1)
         chead(acnt) = "NO3-ATMDEPDRY"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pcfx12(1)
         chead(acnt) = "NO3-ATMDEPWET"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = padtot(1)
         chead(acnt) = "NO3-ATMDEPTOT"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = piflx(1)
         chead(acnt) = "NO3-INDIS"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = ptiflx
         chead(acnt) = "NO3-INTOT"
         clen(acnt) = len_trim(chead(acnt))
      END IF
      acnt = acnt + 1
      aprint(acnt) = tcflx4
      chead(acnt) = "NO3-PROCFLUX-TOT"
      clen(acnt) = len_trim(chead(acnt))
      DO i = 1, 6
         acnt = acnt + 1
         aprint(acnt) = pcflx4(i)
         chead(acnt) = ccflx4(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = pcflx1(1)
      chead(acnt) = "NO3-OUTTOT"
      clen(acnt) = len_trim(chead(acnt))
      IF (NExits > 1) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            !thj corrected subscript from 3 to 1 for nitrate (not nitrite!) in following
            aprint(acnt) = pcflx9(i, 1)
            chead(acnt) = "NO3-OUTDIS-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     material balance
   no3in = padtot(1) + piflx(1) + pcflx4(1) + pcflx4(3) + pcflx4(5)
   no3dif = no3in + pcflx4(2) + pcflx4(4) + pcflx4(6) - pcflx1(1)
   CALL balchk(i3, RChno, DAtim, MEssu, Printu, MSgfl, prno3s, prno3, no3in, no3dif, unitid, i1, &
         & NUwcnt(1))

   IF (PO4fg == 1) THEN

      !       ortho-phosphate printout

      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99051)
         99051 FORMAT(/, 3X, "ORTHO-PHOSPHATE(PO4-P)")
         WRITE(Printu, 99037)
         WRITE(Printu, 99052) DNust(4)
         99052 FORMAT(5X, "DISSOLVED CONCENTRATION", 2X, "(MG/L)", 5X, 1PE10.3)

         IF (ADpofg == 1) THEN
            WRITE(Printu, 99053)
            99053 FORMAT(/, 5X, "CONCENTRATION ASSOCIATED", 12X, "SUSP. SAND  ", &
                  &"SUSP. SILT  SUSP. CLAY")
            WRITE(Printu, 99006)(pspo4(j), j = 1, 3)
         END IF

         WRITE(Printu, 99054) Fluxid, prpo4
         99054 FORMAT(/, 5X, "DISSOLVED STORAGE", 2X, "(", a3, ")", 12X, 1PE10.3)

         IF (ADpofg == 1) THEN
            WRITE(Printu, 99055)
            99055 FORMAT(/, "     STORAGE ON SUSPENDED", 18X, "ON SAND", &
                  &"     ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99009) Fluxid, prspo4
            WRITE(Printu, 99010) Fluxid, prpo4t
         END IF

         WRITE(Printu, 99011) Fluxid
         IF (padfg == 0) THEN
            WRITE(Printu, 99056) piflx(4)
            99056 FORMAT(5X, "INFLOW OF DISSOLVED PO4", 13X, 1PE10.3)
         ELSE
            WRITE(Printu, 99057)
            99057 FORMAT(5X, "INFLOW OF DISSOLVED PO4", 3X, "<---ATMOSPHERIC", &
                  &" DEPOSITION--->     OTHER")
            WRITE(Printu, 99014)
            WRITE(Printu, 99058)
            99058 FORMAT(32X, "NUADDR(3) NUADWT(3)   ATM DEP      IPO4")
            WRITE(Printu, 99016) pcfx11(3), pcfx12(3), padtot(3), piflx(4)
         END IF

         IF (ADpofg == 1) THEN
            WRITE(Printu, 99059)
            99059 FORMAT(/, 5X, "INFLOW OF PO4 ON SEDIMENT", 11X, "   ON SAND", &
                  &"     ON SILT     ON CLAY    ON ALL")
            WRITE(Printu, 99018)(pisflx(j, 2), j = 1, 4)
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = DNust(4)
         chead(acnt) = "PO4-CONCDIS"
         clen(acnt) = len_trim(chead(acnt))
         IF (ADpofg == 1) THEN
            DO i = 1, 3
               acnt = acnt + 1
               aprint(acnt) = pspo4(i)
               chead(acnt) = cspo4(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
         acnt = acnt + 1
         aprint(acnt) = prpo4
         chead(acnt) = "PO4-STORDIS"
         clen(acnt) = len_trim(chead(acnt))
         IF (ADpofg == 1) THEN
            DO i = 1, 4
               acnt = acnt + 1
               aprint(acnt) = prspo4(i)
               chead(acnt) = crspo4(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            acnt = acnt + 1
            aprint(acnt) = prpo4t
            chead(acnt) = "PO4-STOR"
            clen(acnt) = len_trim(chead(acnt))
         END IF
         IF (padfg == 0) THEN
            acnt = acnt + 1
            aprint(acnt) = piflx(4)
            chead(acnt) = "PO4-INDIS"
            clen(acnt) = len_trim(chead(acnt))
         ELSE
            acnt = acnt + 1
            aprint(acnt) = pcfx11(3)
            chead(acnt) = "PO4-ATMDEPDRY"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcfx12(3)
            chead(acnt) = "PO4-ATMDEPWET"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = padtot(3)
            chead(acnt) = "PO4-ATMDEPTOT"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = piflx(4)
            chead(acnt) = "PO4-INDIS"
            clen(acnt) = len_trim(chead(acnt))
         END IF
         IF (ADpofg == 1) THEN
            DO i = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pisflx(i, 2)
               chead(acnt) = "PO4" // cisflx(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF

      !       calculate and print total inflow of po4

      totin = padtot(3) + piflx(4) + pisflx(4, 2)
      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99060) totin
         99060 FORMAT(/, 5X, "TOTAL INFLOW", 24X, 1PE10.3)

         IF (ADpofg == 1) THEN
            WRITE(Printu, 99061)
            99061 FORMAT(/, 5X, "ADSORPTION/DESORPTION", 15X, "SUSP. SAND  ", &
                  &"SUSP. SILT  SUSP. CLAY       TOTAL")
            WRITE(Printu, 99021)(pcflx8(j, 2), j = 1, 4)
            WRITE(Printu, 99062)
            99062 FORMAT(/, 5X, "DEPOSITION/SCOUR", 20X, "   ON SAND     ", &
                  &"ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99023)(pcflx3(j, 2), j = 1, 4)
         END IF

         !         print other gains/losses of po4

         WRITE(Printu, 99063)
         99063 FORMAT(/, 44X, "BENTHAL   BOD DECAY  PHYTOPLANK   ZOOPLANK.", "  BENTH.ALG.")
         WRITE(Printu, 99064)
         99064 FORMAT(5X, "OTHER GAINS/LOSSES", 11X, "TOTAL     RELEASE", &
               &"                  GROWTH       DEATH      GROWTH")
         WRITE(Printu, 99026) tcflx7, (pcflx7(j), j = 1, 5)

         WRITE(Printu, 99065) pcflx1(4)
         99065 FORMAT(/, 5X, "TOTAL OUTFLOW OF DISSOLVED PO4", 6X, 1PE10.3)

         IF (ADpofg == 1) THEN
            WRITE(Printu, 99066)
            99066 FORMAT(/, 5X, "TOTAL OUTFLOW OF PO4 ON SEDIMENT", 4X, &
                  &"   ON SAND     ON SILT     ON CLAY       TOTAL")
            WRITE(Printu, 99029)(pcflx2(j, 2), j = 1, 4)
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = totin
         chead(acnt) = "PO4-INTOT"
         clen(acnt) = len_trim(chead(acnt))
         IF (ADpofg == 1) THEN
            DO i = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pcflx8(i, 2)
               chead(acnt) = "PO4" // ccflx8(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            DO i = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pcflx3(i, 2)
               chead(acnt) = "PO4" // ccflx3(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
         acnt = acnt + 1
         aprint(acnt) = tcflx7
         chead(acnt) = "PO4-PROCFLUX-TOT"
         clen(acnt) = len_trim(chead(acnt))
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = pcflx7(i)
            chead(acnt) = ccflx7(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = pcflx1(4)
         chead(acnt) = "PO4-OUTDIS"
         clen(acnt) = len_trim(chead(acnt))
         IF (ADpofg == 1) THEN
            DO i = 1, 4
               acnt = acnt + 1
               aprint(acnt) = pcflx2(i, 2)
               chead(acnt) = "PO4" // ccflx2(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END IF
      END IF

      !       calculate and print total outflow of po4

      totout = pcflx1(4) + pcflx2(4, 2)
      IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
         WRITE(Printu, 99030) totout

         IF (NExits > 1) THEN
            WRITE(Printu, 99067)
            99067 FORMAT(/, 5X, "DISSOLVED OUTFLOW FOR EACH EXIT")
            DO n = 1, NExits
               WRITE(Printu, 99032) n, pcflx9(n, 4)
            END DO

            IF (ADpofg == 1) THEN
               WRITE(Printu, 99068)
               99068 FORMAT(/, 5X, "OUTFLOW ON SEDIMENT FOR EACH EXIT", 3X, &
                     &"   ON SAND     ON SILT     ON CLAY       TOTAL")
               DO n = 1, NExits
                  WRITE(Printu, 99034) n, (pcfx10(n, k, 2), k = 1, 4)
               END DO
            END IF
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = totout
         chead(acnt) = "PO4-OUTTOT"
         clen(acnt) = len_trim(chead(acnt))
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = pcflx9(i, 4)
            chead(acnt) = "PO4-OUTDIS-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
            IF (ADpofg == 1) THEN
               DO j = 1, 4
                  acnt = acnt + 1
                  aprint(acnt) = pcfx10(i, j, 2)
                  chead(acnt) = "PO4" // ccfx10(j)
                  DO ix = 1, jlen
                     chead(acnt) = trim(chead(acnt)) // cstr(ix)
                  END DO
                  clen(acnt) = len_trim(chead(acnt))
               END DO
            END IF
         END DO
      END IF

      !       material balance

      !       calculate quantity of po4 entering rchres
      po4in = padtot(3) + piflx(4) + pisflx(4, 2) - pcflx3(4, 2) + pcflx7(1) + pcflx7(2) &
            & + pcflx7(4)

      !       calculate net gain or loss of po4 to the rchres
      po4dif = po4in + pcflx7(3) + pcflx7(5) - pcflx1(4) - pcflx2(4, 2)

      CALL balchk(i3, RChno, DAtim, MEssu, Printu, MSgfl, prpo4s, prpo4t, po4in, po4dif, unitid, &
            & i1, NUwcnt(1))

   END IF

   IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(8) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'RCHRES  ',RCHNO,'NUTRX   ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "RCHRES  ", RChno, "NUTRX   ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(8) = -BFlag(8)
      END IF
      !       WRITE (BINU) I1,'RCHRES  ',RCHNO,'NUTRX   ',UNITFG,
      !    1               LEV,(EXDAT(J),J=1,5),(APRINT(J),J=1,ACNT)
      CALL binrec(Binu, "RCHRES  ", RChno, "NUTRX   ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99006 FORMAT("     WITH SEDIMENT", 2X, "(MG/KG)", 14X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3)
   99009 FORMAT(7X, "SEDIMENT", 2X, "(", a3, ")", 19X, 3(1PE10.3, 2X), 1PE10.3)
   99010 FORMAT(/, "     TOTAL STORAGE", 2X, "(", a3, ")", 16X, 1PE10.3)
   99011 FORMAT(/, "   FLUXES (", a3, ")")
   99014 FORMAT(38X, "DRY       WET     TOTAL    INFLOW")
   99016 FORMAT(31X, 5(1PE10.3))
   99018 FORMAT(39X, 4(2X, 1PE10.3))
   99021 FORMAT(7X, "(POSITIVE INDICATES ADSORPTION)", 3X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, &
         & 1PE10.3)
   99023 FORMAT(7X, "(POSITIVE INDICATES DEPOSITION)", 3X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, &
         & 1PE10.3)
   99026 FORMAT(7X, "(POS. INDICATES GAIN)", 1X, 8(1PE10.3, 2X))
   99029 FORMAT(41X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3, 2X, 1PE10.3)
   99030 FORMAT(/, "     TOTAL OUTFLOW", 23X, 1PE10.3)
   99032 FORMAT(7X, "EXIT", i3, 27X, 1PE10.3)
   99034 FORMAT(7X, "EXIT", i3, 25X, 4(2X, 1PE10.3))
   99037 FORMAT(/, 3X, "STATE VARIABLES")
   99038 FORMAT(5X, "CONCENTRATION  (MG/L)", 15X, 1PE10.3)
   99039 FORMAT(/, 5X, "STORAGE (", a3, ")", 11X, 1PE10.3)
   99040 FORMAT(5X, "INFLOW", 18X, 1PE10.3)
   99045 FORMAT(/, 5X, "OUTFLOWS", 21X, "TOTAL", 6X, "INDIVIDUAL GATE OUTFLOWS", /, 32X, &
         "OUTFLOW", &
         & 2X, 5(i10, 2X))
   99046 FORMAT(29X, 6(1PE10.3, 2X))
   99047 FORMAT(/, 5X, "OUTFLOW", 17X, 1PE10.3)

END SUBROUTINE nutprt


!     4.2(3).9.7

SUBROUTINE nutrb
   USE hspf_scratch_crhnu, ONLY: &
         ivl1, &
         nexits, &
         nuaddx, &
         nuadep, &
         nuadpx, &
         nuadwx, &
         nuc10x, &
         nucf1, &
         nucf10, &
         nucf11, &
         nucf12, &
         nucf1x, &
         nucf2, &
         nucf2x, &
         nucf3, &
         nucf3x, &
         nucf4, &
         nucf4x, &
         nucf5, &
         nucf5x, &
         nucf6, &
         nucf6x, &
         nucf7, &
         nucf7x, &
         nucf8, &
         nucf8x, &
         nucf9, &
         nucf9x, &
         nuif1, &
         nuif2, &
         rcdnux, &
         rcsnux, &
         tnuc1x, &
         tnuc2x, &
         tnucf1, &
         tnucf2, &
         tnuif, &
         tnuifx
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle subroutine group nutrx

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NUTRX2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, k, n

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 4
      IF (RCdnux(i) >= 1) PAd(RCdnux(i) + IVl1) = NUif1(i, 1)
      IF (TNuifx(i) >= 1) PAd(TNuifx(i) + IVl1) = TNuif(i)
      IF (NUcf1x(i) >= 1) PAd(NUcf1x(i) + IVl1) = NUcf1(i, 1)
      IF (TNuc1x(i) >= 1) PAd(TNuc1x(i) + IVl1) = TNucf1(i)
      DO j = 1, 2
         IF (NUcf2x(i, j) >= 1) PAd(NUcf2x(i, j) + IVl1) = NUcf2(i, j, 1)
         IF (NUcf3x(i, j) >= 1) PAd(NUcf3x(i, j) + IVl1) = NUcf3(i, j, 1)
         IF (NUcf8x(i, j) >= 1) PAd(NUcf8x(i, j) + IVl1) = NUcf8(i, j, 1)
      END DO
   END DO

   DO i = 1, 7
      IF (NUcf4x(i) >= 1) PAd(NUcf4x(i) + IVl1) = NUcf4(i, 1)
   END DO

   DO i = 1, 8
      IF (NUcf5x(i) >= 1) PAd(NUcf5x(i) + IVl1) = NUcf5(i, 1)
   END DO

   IF (NUcf6x(1) >= 1) PAd(NUcf6x(1) + IVl1) = NUcf6(1, 1)

   DO i = 1, 6
      IF (NUcf7x(i) >= 1) PAd(NUcf7x(i) + IVl1) = NUcf7(i, 1)
   END DO

   IF (NExits > 1) THEN
      DO j = 1, 4
         DO n = 1, NExits
            IF (NUcf9x(n, j) >= 1) PAd(NUcf9x(n, j) + IVl1) = NUcf9(n, j, 1)
            IF (TNuc2x(n, j) >= 1) PAd(TNuc2x(n, j) + IVl1) = TNucf2(n, j)
         END DO
      END DO

      DO k = 1, 2
         DO j = 1, 4
            DO n = 1, NExits
               IF (NUc10x(n, j, k) >= 1) PAd(NUc10x(n, j, k) + IVl1) = NUcf10(n, j, k, 1)
            END DO
         END DO
      END DO
   END IF

   DO i = 1, 3
      IF (NUaddx(i) >= 1) PAd(NUaddx(i) + IVl1) = NUcf11(i, 1)
      IF (NUadwx(i) >= 1) PAd(NUadwx(i) + IVl1) = NUcf12(i, 1)
      IF (NUadpx(i) >= 1) PAd(NUadpx(i) + IVl1) = NUadep(i)
   END DO

   DO k = 1, 2
      DO j = 1, 4
         IF (RCsnux(j, k) >= 1) PAd(RCsnux(j, k) + IVl1) = NUif2(j, k, 1)
      END DO
   END DO

END SUBROUTINE nutrb


!     4.2(3).8.7

SUBROUTINE nutrp
   USE hspf_scratch_crhnu, ONLY: &
         dnus2x, &
         dnust, &
         dnust2, &
         dnustx, &
         ivl1, &
         nust, &
         nustx, &
         rsnh4, &
         rsnh4x, &
         rspo4, &
         rspo4x, &
         snh4, &
         snh4x, &
         spo4, &
         spo4x
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle subroutine group nutrx

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NUTRX2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 6
      IF (DNustx(i) >= 1) PAd(DNustx(i) + IVl1) = DNust(i)
      IF (DNus2x(i) >= 1) PAd(DNus2x(i) + IVl1) = DNust2(i)
   END DO

   DO i = 1, 3
      IF (SNh4x(i) >= 1) PAd(SNh4x(i) + IVl1) = SNh4(i)
      IF (SPo4x(i) >= 1) PAd(SPo4x(i) + IVl1) = SPo4(i)
   END DO

   DO i = 1, 12
      IF (RSnh4x(i) >= 1) PAd(RSnh4x(i) + IVl1) = RSnh4(i)
      IF (RSpo4x(i) >= 1) PAd(RSpo4x(i) + IVl1) = RSpo4(i)
   END DO

   DO i = 1, 4
      IF (NUstx(i) >= 1) PAd(NUstx(i) + IVl1) = NUst(i, 1)
   END DO

END SUBROUTINE nutrp


!     4.2(3).10.3.7

SUBROUTINE nutrst(Lev)
   USE hspf_scratch_crhnu, ONLY: &
         adnhfg, &
         adpofg, &
         nexits, &
         no2fg, &
         nucf1, &
         nucf10, &
         nucf11, &
         nucf12, &
         nucf2, &
         nucf3, &
         nucf4, &
         nucf5, &
         nucf6, &
         nucf7, &
         nucf8, &
         nucf9, &
         nuif1, &
         nuif2, &
         nust, &
         po4fg, &
         tamfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux and state variables for subroutine group nutrx

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NUTRX2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i4, i5, i6, i7

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   i5 = 5
   i6 = 6
   i7 = 7

   !     no3
   NUif1(1, Lev) = 0.0
   NUcf1(1, Lev) = 0.0
   NUcf11(1, Lev) = 0.0
   NUcf12(1, Lev) = 0.0
   CALL setvec(i6, 0.0, NUcf4(1, Lev))

   IF (NExits > 1) CALL setvec(NExits, 0.0, NUcf9(1, 1, Lev))

   !     save storage for bal check
   NUst(1, Lev) = NUst(1, 1)

   !     tam
   IF (TAmfg == 1) THEN
      NUif1(2, Lev) = 0.0
      NUcf1(2, Lev) = 0.0
      NUcf11(2, Lev) = 0.0
      NUcf12(2, Lev) = 0.0

      CALL setvec(i7, 0.0, NUcf5(1, Lev))

      IF (ADnhfg == 1) THEN
         CALL setvec(i4, 0.0, NUif2(1, 1, Lev))
         CALL setvec(i4, 0.0, NUcf2(1, 1, Lev))
         CALL setvec(i4, 0.0, NUcf3(1, 1, Lev))
         CALL setvec(i4, 0.0, NUcf8(1, 1, Lev))
      END IF

      IF (NExits > 1) THEN
         CALL setvec(NExits, 0.0, NUcf9(1, 2, Lev))

         IF (ADnhfg == 1) THEN
            DO i = 1, 4
               CALL setvec(NExits, 0.0, NUcf10(1, i, 1, Lev))
            END DO
         END IF
      END IF

      !       save storage for bal check
      NUst(2, Lev) = NUst(2, 1)

   END IF

   !     no2
   IF (NO2fg == 1) THEN
      NUif1(3, Lev) = 0.0
      NUcf1(3, Lev) = 0.0
      NUcf6(1, Lev) = 0.0

      IF (NExits > 1) CALL setvec(NExits, 0.0, NUcf9(1, 3, Lev))

      !       save storage for bal check
      NUst(3, Lev) = NUst(3, 1)

   END IF

   !     po4
   IF (PO4fg == 1) THEN
      NUif1(4, Lev) = 0.0
      NUcf1(4, Lev) = 0.0
      NUcf11(3, Lev) = 0.0
      NUcf12(3, Lev) = 0.0

      CALL setvec(i5, 0.0, NUcf7(1, Lev))

      IF (ADpofg == 1) THEN
         CALL setvec(i4, 0.0, NUif2(1, 2, Lev))
         CALL setvec(i4, 0.0, NUcf2(1, 2, Lev))
         CALL setvec(i4, 0.0, NUcf3(1, 2, Lev))
         CALL setvec(i4, 0.0, NUcf8(1, 2, Lev))
      END IF

      IF (NExits > 1) THEN
         CALL setvec(NExits, 0.0, NUcf9(1, 4, Lev))

         IF (ADpofg == 1) THEN
            DO i = 1, 4
               CALL setvec(NExits, 0.0, NUcf10(1, i, 2, Lev))
            END DO
         END IF
      END IF

      !       save storage for bal check
      NUst(4, Lev) = NUst(4, 1)

   END IF

END SUBROUTINE nutrst
