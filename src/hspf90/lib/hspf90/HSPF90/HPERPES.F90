SUBROUTINE ppest
   USE hspf_crintp_storage, ONLY: &
         file => crinv2_file, &
         outlev => crinv2_outlev
   USE hspf_scratch_cplpe, ONLY: &
         acvfg, &
         adopfg, &
         aps, &
         apspm, &
         axst, &
         delt60, &
         gpspm, &
         ips, &
         lcvfg, &
         lps, &
         lpspm, &
         lsno, &
         lxst, &
         messu, &
         msgfl, &
         npst, &
         peacnm, &
         peadfg, &
         peafxm, &
         pscfx5, &
         pscfx6, &
         psflag, &
         pswcnt, &
         scvfg, &
         soilm, &
         sps, &
         spspm, &
         sxst, &
         totpst, &
         tps, &
         ucvfg, &
         ups, &
         upspm, &
         uunits, &
         uxst
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section pest

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PEST1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: adopf4, i, i1, i2a, i2b, i4a, i4b, k, l, n, retcod, sub, subbas, subi
   CHARACTER(60) :: headg
   REAL :: r0
   REAL, DIMENSION(4) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL firstp, itable, mdatbl, nonsvp, rtable, soldat, storge, svalp, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   r0 = 0.0

   IF (OUtlev > 1) THEN
      !       processing section message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION PEST")
   END IF

   !     initialize month-data input
   i = 108
   CALL zipr(i, r0, PEafxm)
   CALL zipr(i, r0, PEacnm)

   !     initialize atmospheric deposition fluxes
   i = 45
   CALL zipr(i, r0, PScfx5)
   CALL zipr(i, r0, PScfx6)

   MSgfl = FIle(15)

   !     warning and error message counter initialization
   PSwcnt(1) = 0
   PSwcnt(2) = 0
   PSwcnt(3) = 0
   PSwcnt(4) = 0
   PSwcnt(5) = 0
   PSwcnt(6) = 0

   !     heading for printing out total storages in surface, upper,
   !     lower, and active groundwater layers
   headg = "     Cryst       Ads      Soln"

   !     table-type pest-flags
   i2a = 86
   i4a = 7
   CALL itable(i2a, i1, i4a, UUnits, PSflag)

   !     get atmospheric deposition flags - table-type pest-ad-flags
   i2a = 87
   i4a = 18
   CALL itable(i2a, i1, i4a, UUnits, PEadfg)

   !     read in month-data tables where necessary
   DO l = 1, 3
      DO i = 1, 3
         n = 6 * (l - 1) + 2 * (i - 1) + 1
         IF (PEadfg(n) > 0) THEN
            !           monthly flux must be read
            CALL mdatbl(PEadfg(n), PEafxm(1, l, i), retcod)
            !           convert units to internal - not done by MDATBL
            !           from lb/ac.day to lb/ac.ivl or from kg/ha.day to kg/ha.ivl
            DO k = 1, 12
               PEafxm(k, l, i) = PEafxm(k, l, i) * DElt60 / 24.0
            END DO
         END IF
         IF (PEadfg(n + 1) > 0) THEN
            !           monthly ppn conc must be read
            CALL mdatbl(PEadfg(n + 1), PEacnm(1, l, i), retcod)
            !           convert units to internal - not done by MDATBL
            IF (UUnits == 1) THEN
               !             convert from mg/l to lb/ac.in
               DO k = 1, 12
                  PEacnm(k, l, i) = PEacnm(k, l, i) * 0.226635
               END DO
            ELSE IF (UUnits == 2) THEN
               !             convert from mg/l to kg/ha.in
               DO k = 1, 12
                  PEacnm(k, l, i) = PEacnm(k, l, i) * 0.01
               END DO
            END IF
         END IF
      END DO
   END DO

   !     table-type soil-data
   CALL soldat(UUnits, SOilm, rval)

   !     initialize table-type subscripts
   sub = 0
   subi = 0

   !     pesticide loop
   DO l = 1, NPst
      IF (OUtlev > 2) THEN
         !         delimeter
         WRITE(MEssu, 99002)
         99002 FORMAT(/, " ", 90("-"))
      END IF
      !       table-type pest-id
      i2a = 88
      i4a = 5
      CALL rtable(i2a, l, i4a, UUnits, GPspm(1, l))

      !       get pesticide parameters
      subbas = (l - 1) * 4

      !       casentry adopfg(l)
      adopf4 = ADopfg(l)

      IF (adopf4 == 1) THEN
         !         first order kinetics
         i2a = 89
         i2b = 90
         i4a = 2
         CALL firstp(OUtlev, UUnits, DElt60, i2a, l, i4a, i2b, subbas, i4a, i1, i1, LSno, MEssu, &
               & MSgfl, PSwcnt(6), GPspm(6, l), SPspm(1, l), UPspm(1, l), LPspm(1, l), APspm(1, l))

      ELSE IF (adopf4 == 2) THEN
         !         freundlich isotherm - single valued
         i2a = 91
         i2b = 92
         CALL svalp(OUtlev, MEssu, UUnits, i2a, l, i2b, subbas, GPspm(8, l), SPspm(3, l), UPspm(3, &
               l) &
               & , LPspm(3, l), APspm(3, l))

      ELSE IF (adopf4 == 3) THEN
         !         freundlich isotherm - non single valued
         i2a = 91
         i2b = 93
         CALL nonsvp(OUtlev, MEssu, UUnits, i2a, l, i2b, subbas, GPspm(8, l), SPspm(3, l), &
               & UPspm(3, l), LPspm(3, l), APspm(3, l))
      END IF

      !       table-type pst-degrad - degradation parameters
      i2a = 94
      i4a = 4
      CALL rtable(i2a, l, i4a, UUnits, rval)
      SPspm(8, l) = rval(1)
      UPspm(8, l) = rval(2)
      LPspm(8, l) = rval(3)
      APspm(8, l) = rval(4)

      !       state variables
      SCvfg(l) = 1
      UCvfg(l) = 1
      LCvfg(l) = 1
      ACvfg(l) = 1

      !       process input of initial storages
      i2a = 95
      i2b = 96
      i4a = 3
      i4b = 1
      CALL storge(MEssu, OUtlev, UUnits, i2a, i4a, headg, i2b, i4b, sub, subi, SPs(1, l), UPs(1, l)&
            , &
            & IPs(l), LPs(1, l), APs(1, l), TPs(1, l), TOtpst(l))

      IF (ADopfg(l) == 1) THEN
         IF (OUtlev > 1) THEN
            !           move chry message
            WRITE(MEssu, 99003)
            99003 FORMAT(/, " ANY INITIAL STORAGES OF CRYSTALLINE PESTICIDE ", &
                  &"WILL BE MOVED TO ADSORBED", /, " STATE BECAUSE FIRST-ORDER ", &
                  &"ADSORPTION/DESORPTION TECHNIQUE DOES NOT", /, &
                  " HANDLE CRYSTALLINE MATERIAL")
         END IF

         SPs(2, l) = SPs(2, l) + SPs(1, l)
         UPs(2, l) = UPs(2, l) + UPs(1, l)
         LPs(2, l) = LPs(2, l) + LPs(1, l)
         APs(2, l) = APs(2, l) + APs(1, l)

         SPs(1, l) = 0.0
         UPs(1, l) = 0.0
         LPs(1, l) = 0.0
         APs(1, l) = 0.0
      END IF

      IF (ADopfg(l) == 3) THEN
         !         set values of "last" adsorbed conc equal to initial value
         SXst(l) = SPs(2, l)
         UXst(l) = UPs(2, l)
         LXst(l) = LPs(2, l)
         AXst(l) = APs(2, l)
      END IF
      !       end of pest loop
   END DO

   IF (OUtlev > 1) THEN
      !       end processing message
      WRITE(MEssu, 99004)
      99004 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION PEST")
   END IF

END SUBROUTINE ppest


SUBROUTINE pest
   USE hspf_scratch_cplpe, ONLY: &
         acvfg, &
         adopfg, &
         alsm, &
         aps, &
         apspm, &
         axjct, &
         axst, &
         datim, &
         day, &
         dayfg, &
         degps, &
         frac, &
         fracfp, &
         gpspm, &
         ips, &
         itmxps, &
         ivl1, &
         lcvfg, &
         lgtfp, &
         lgtmp, &
         lipss, &
         lipssx, &
         lisdps, &
         lisdpx, &
         llsm, &
         lps, &
         lpspm, &
         lsno, &
         lxjct, &
         lxst, &
         messu, &
         mon, &
         msgfl, &
         mst, &
         mstfp, &
         mstlfg, &
         ndays, &
         npst, &
         nxtmon, &
         peacfp, &
         peacnm, &
         peaddr, &
         peadep, &
         peadfg, &
         peadwt, &
         peaffp, &
         peafxm, &
         popst, &
         prec, &
         precfp, &
         psecnt, &
         pstfg, &
         pswcnt, &
         scvfg, &
         sdps, &
         sedfg, &
         slme, &
         slsm, &
         sltfp, &
         sltmp, &
         sopest, &
         sosdfp, &
         sosdps, &
         sosed, &
         sps, &
         spspm, &
         sspss, &
         sxjct, &
         sxst, &
         topst, &
         totpst, &
         tps, &
         tpst, &
         tspss, &
         ucvfg, &
         ulsm, &
         ultfp, &
         ultmp, &
         ups, &
         upspm, &
         uxjct, &
         uxst
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate pesticide behavior in detail

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PEST2 + + +

   !  + + + SAVES + + +
   CHARACTER(4), DIMENSION(4), SAVE :: layid
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: adeg, fsd, ipst, ldeg, peadcn, peadfx, sdeg, udeg
   REAL, DIMENSION(3) :: apst, lpst, spst, sspst, upst
   INTEGER :: flgval, i, j, l, m, n, reqfg, tmpfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam
   REAL, DIMENSION(2) :: sdpst
   REAL, DIMENSION(5) :: tspst

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA layid/"SURF", "UPPR", "LOWR", "GRND"/
   DATA tssub/1, 1/
   DATA optyp, secnam/"PERLND", "PEST  "/

   !  + + + EXTERNALS + + +
   EXTERNAL agrget, hreqts, pstrxn, sdfrac, sedmov, submov, topmov

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get time series needed for agrichemical sections

   !     determine if temperature related timseries are needed
   tmpfg = 0
   DO l = 1, NPst
      IF (ADopfg(l) == 1) tmpfg = 1
   END DO

   CALL agrget(MEssu, MSgfl, DAtim, LSno, SEdfg, MStlfg, PStfg, tmpfg, IVl1, SOsdfp, MStfp, &
         & FRacfp, SLtfp, ULtfp, LGtfp, secnam, SOsed, MSt, FRac, SLtmp, ULtmp, LGtmp)
   !THJ      PREC= PAD(PRECFP+IVL1)
   reqfg = 2
   tsnam = "PREC  "
   CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, PRec)

   !     get lateral inflow
   DO j = 1, 3
      DO i = 1, 5
         IF (LIpssx(i, j) >= 1) THEN
            !           lateral inflow of dissolved pesticide
            LIpss(i, j) = PAd(LIpssx(i, j) + IVl1)
         ELSE
            !           no lateral inflow
            LIpss(i, j) = 0.0
         END IF
      END DO
      DO i = 1, 2
         IF (LIsdpx(i, j) >= 1) THEN
            !           lateral inflow of sediment-associated pesticide
            LIsdps(i, j) = PAd(LIsdpx(i, j) + IVl1)
         ELSE
            !           no lateral inflow
            LIsdps(i, j) = 0.0
         END IF
      END DO
   END DO

   !     compute atmospheric deposition influx
   DO j = 1, 3
      DO i = 1, 3
         n = 6 * (j - 1) + 2 * (i - 1) + 1
         !         dry deposition
         IF (PEadfg(n) <= -1) THEN
            !THJ            PEADDR(J,I)= PAD(PEAFFP(J,I)+IVL1)
            reqfg = 4
            opfgnm = "PEADFG"
            tsnam = "PEADFX"
            tssub(1) = j
            tssub(2) = i
            CALL hreqts(PEaffp(j, i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, PEadfg(n), peadfx)
            PEaddr(j, i) = peadfx
         ELSE IF (PEadfg(n) >= 1) THEN
            PEaddr(j, i) = dayval(PEafxm(MOn, j, i), PEafxm(NXtmon, j, i), DAy, NDays)
         ELSE
            PEaddr(j, i) = 0.0
         END IF
         !         wet deposition
         IF (PEadfg(n + 1) <= -1) THEN
            !THJ            PEADWT(J,I)= PREC*PAD(PEACFP(J,I)+IVL1)
            reqfg = 4
            opfgnm = "PEADFG"
            tsnam = "PEADCN"
            tssub(1) = j
            tssub(2) = i
            CALL hreqts(PEacfp(j, i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, PEadfg(n + 1), peadcn)
            PEadwt(j, i) = PRec * peadcn
         ELSE IF (PEadfg(n + 1) >= 1) THEN
            PEadwt(j, i) = PRec * dayval(PEacnm(MOn, j, i), PEacnm(NXtmon, j, i), DAy, NDays)
         ELSE
            PEadwt(j, i) = 0.0
         END IF
         PEadep(j, i) = PEaddr(j, i) + PEadwt(j, i)
      END DO
   END DO
   tssub(1) = 1
   tssub(2) = 1

   DO l = 1, NPst

      !       add atmospheric deposition and lateral inflow
      SPs(1, l) = SPs(1, l) + LIsdps(1, l) + PEadep(l, 1)
      SPs(2, l) = SPs(2, l) + LIsdps(2, l) + PEadep(l, 2)
      SPs(3, l) = SPs(3, l) + LIpss(1, l) + PEadep(l, 3)
      UPs(3, l) = UPs(3, l) + LIpss(2, l)
      IPs(l) = IPs(l) + LIpss(3, l)

      !       assign segment-wide topsoil storages to local variables
      DO m = 1, 3
         spst(m) = SPs(m, l)
         upst(m) = UPs(m, l)
      END DO

      ipst = IPs(l)

      !       perform reactions on pesticides in the surface layer storage
      CALL pstrxn(LSno, DAyfg, MEssu, MSgfl, DAtim, SLtmp, MSt(1), SLsm, layid(1), ADopfg(l), &
            & ITmxps(l), GPspm(1, l), SPspm(1, l), PSwcnt, PSecnt, SCvfg(l), SXjct(l), SXst(l), &
            & spst, sdeg)

      !       perform reactions on pesticides in the upper layer
      !       principal storage
      CALL pstrxn(LSno, DAyfg, MEssu, MSgfl, DAtim, ULtmp, MSt(2), ULsm, layid(2), ADopfg(l), &
            & ITmxps(l), GPspm(1, l), UPspm(1, l), PSwcnt, PSecnt, UCvfg(l), UXjct(l), UXst(l), &
            & upst, udeg)

      IF (SOsed > 0.0) THEN
         !         there is sediment/soil being eroded from the land surface

         !         determine the fraction of pesticide in the surface layer
         !         storage being removed on/with sediment
         CALL sdfrac(SOsed, SLme, LSno, DAtim, MEssu, MSgfl, PSwcnt(1), PSwcnt(2), fsd)

         !         transport crystalline pesticide with/on sediment
         CALL sedmov(fsd, spst(1), sdpst(1))

         !         transport adsorbed pesticide with/on sediment
         CALL sedmov(fsd, spst(2), sdpst(2))
      ELSE
         !         there is no sediment/soil being eroded from the land
         !         surface so zero fluxes
         sdpst(1) = 0.0
         sdpst(2) = 0.0

      END IF

      !       move solution pesticide with water in the topsoil layers
      CALL topmov(FRac, spst(3), upst(3), ipst, tspst)

      !       subsoil processes

      !       update storages for lateral inflows
      LPs(3, l) = LPs(3, l) + LIpss(4, l)
      APs(3, l) = APs(3, l) + LIpss(5, l)

      !       assign subsoil storages to local variables
      DO m = 1, 3
         lpst(m) = LPs(m, l)
         apst(m) = APs(m, l)
      END DO

      !       perform reactions on pesticides in the lower layer storage
      CALL pstrxn(LSno, DAyfg, MEssu, MSgfl, DAtim, LGtmp, MSt(4), LLsm, layid(3), ADopfg(l), &
            & ITmxps(l), GPspm(1, l), LPspm(1, l), PSwcnt, PSecnt, LCvfg(l), LXjct(l), LXst(l), &
            & lpst, ldeg)

      !       perform reactions on pesticides in the active
      !       groundwater storage
      CALL pstrxn(LSno, DAyfg, MEssu, MSgfl, DAtim, LGtmp, MSt(5), ALsm, layid(4), ADopfg(l), &
            & ITmxps(l), GPspm(1, l), APspm(1, l), PSwcnt, PSecnt, ACvfg(l), AXjct(l), AXst(l), &
            & apst, adeg)

      !       transport solution pesticide in the subsurface layers
      CALL submov(tspst(3), FRac(6), FRac(7), FRac(8), lpst(3), apst(3), sspst)

      !       assign segment-wide storages and fluxes to permanent storage
      !       locations
      !       storages
      DO m = 1, 3
         SPs(m, l) = spst(m)
         UPs(m, l) = upst(m)
         LPs(m, l) = lpst(m)
         APs(m, l) = apst(m)
         !         total storage of various forms
         TPs(m, l) = spst(m) + upst(m) + lpst(m) + apst(m)
      END DO

      IPs(l) = ipst

      !       add solution pesticide in interflow storages to total
      !       storage
      TPs(3, l) = TPs(3, l) + ipst

      !       fluxes
      DO j = 1, 2
         SDps(j, l) = sdpst(j)
      END DO

      DO j = 1, 5
         TSpss(j, l) = tspst(j)
      END DO

      DO j = 1, 3
         SSpss(j, l) = sspst(j)
      END DO

      DEgps(1, l) = sdeg
      DEgps(2, l) = udeg
      DEgps(3, l) = ldeg
      DEgps(4, l) = adeg

      !       total pesticide degraded
      DEgps(5, l) = sdeg + udeg + ldeg + adeg

      !       find total pesticide outflow of this pesticide due
      !       to water and land surface erosion
      SOsdps(l) = sdpst(1) + sdpst(2)
      SOpest(l) = SOsdps(l) + TSpss(1, l)
      POpst(l) = tspst(1) + tspst(5) + sspst(3)
      TOpst(l) = SOsdps(l) + POpst(l)

      !       total pesticide
      TPst(1, l) = SPs(1, l) + SPs(2, l) + SPs(3, l)
      TPst(2, l) = UPs(1, l) + UPs(2, l) + UPs(3, l)
      TPst(3, l) = IPs(l)
      TPst(4, l) = LPs(1, l) + LPs(2, l) + LPs(3, l)
      TPst(5, l) = APs(1, l) + APs(2, l) + APs(3, l)
      TOtpst(l) = TPs(1, l) + TPs(2, l) + TPs(3, l)

   END DO

END SUBROUTINE pest


SUBROUTINE nonsvp(Outlev, Messu, Uunits, Gnum, Gsub, Num, Subbas, Gparm, Sparm, Uparm, Lparm, &
      & Aparm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process parameters required for non-single-valued freundlich
   !     adsorption/desorption calculations

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(IN) :: Gnum
   INTEGER, INTENT(IN) :: Gsub
   INTEGER, INTENT(IN) :: Num
   INTEGER, INTENT(IN) :: Subbas
   REAL, INTENT(INOUT), DIMENSION(1) :: Gparm
   REAL, INTENT(INOUT), DIMENSION(5) :: Sparm
   REAL, INTENT(INOUT), DIMENSION(5) :: Uparm
   REAL, INTENT(INOUT), DIMENSION(5) :: Lparm
   REAL, INTENT(INOUT), DIMENSION(5) :: Aparm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OUTLEV - run interpreter output level
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     UUNITS - system of units   1-english, 2-metric
   !     GNUM   - ???
   !     GSUB   - ???
   !     NUM    - ???
   !     SUBBAS - ???
   !     GPARM  - ???
   !     SPARM  - ???
   !     UPARM  - ???
   !     LPARM  - ???
   !     APARM  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: cmax
   INTEGER :: i1, sub

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL nsvtab, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   IF (Outlev > 2) THEN
      !       processing parameters message
      WRITE(Messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PARAMETERS TO BE USED FOR NON-SINGLE-VALUED ", &
            &"FREUNDLICH ADSORPTION/DESORPTION CALCULATIONS")
   END IF

   !     get cmax - maximum solubility
   CALL rtable(Gnum, Gsub, i1, Uunits, Gparm)
   cmax = Gparm(1)

   IF (Outlev > 2) THEN
      !       processing surface layer message
      WRITE(Messu, 99002)
      99002 FORMAT(/, " PARAMETERS FOR SURFACE LAYER")
   END IF
   sub = Subbas + 1
   CALL nsvtab(Num, sub, Uunits, cmax, Sparm)

   IF (Outlev > 2) THEN
      !       processing upper layer message
      WRITE(Messu, 99003)
      99003 FORMAT(/, " PARAMETERS FOR THE UPPER LAYER")
   END IF
   sub = Subbas + 2
   CALL nsvtab(Num, sub, Uunits, cmax, Uparm)

   IF (Outlev > 2) THEN
      !       processing lower layer message
      WRITE(Messu, 99004)
      99004 FORMAT(/, " PARAMETERS FOR THE LOWER LAYER")
   END IF
   sub = Subbas + 3
   CALL nsvtab(Num, sub, Uunits, cmax, Lparm)

   IF (Outlev > 2) THEN
      !       processing groundwater layer message
      WRITE(Messu, 99005)
      99005 FORMAT(/, " PARAMETERS FOR THE ACTIVE GROUNDWATER LAYER")
   END IF
   sub = Subbas + 4
   CALL nsvtab(Num, sub, Uunits, cmax, Aparm)

END SUBROUTINE nonsvp


SUBROUTINE nsvtab(Tnum, Tsub, Uunits, Cmax, Parm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process a table containing non-single-valued freundlich reaction
   !     parameters

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tnum
   INTEGER, INTENT(IN) :: Tsub
   INTEGER, INTENT(IN) :: Uunits
   REAL, INTENT(IN) :: Cmax
   REAL, INTENT(OUT), DIMENSION(5) :: Parm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TNUM   - ???
   !     TSUB   - ???
   !     UUNITS - system of units   1-english, 2-metric
   !     CMAX   - ???
   !     PARM   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i4
   REAL, DIMENSION(4) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   CALL rtable(Tnum, Tsub, i4, Uunits, rval)

   !     fixed capacity - xfix
   Parm(1) = rval(1)

   !     freundlich k
   Parm(3) = rval(2)

   !     freundlich n1 - store its inverse
   Parm(4) = 1.0 / rval(3)

   !     freundlich n2 - store its inverse
   Parm(5) = 1.0 / rval(4)

   !     calculate xmax - max adsorption capacity
   Parm(2) = Parm(3) * (Cmax**Parm(4)) + Parm(1)

END SUBROUTINE nsvtab


!     4.2(1).9.5.4

SUBROUTINE degras(Degcon, Cmad, Cmcy, Cmsu, Degcm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Degrade chemical by a simple degradation constant
   !     chemical storage units are in mass/area

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Degcon
   REAL, INTENT(INOUT) :: Cmad
   REAL, INTENT(INOUT) :: Cmcy
   REAL, INTENT(INOUT) :: Cmsu
   REAL, INTENT(OUT) :: Degcm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DEGCON - ???
   !     CMAD   - ???
   !     CMCY   - ???
   !     CMSU   - ???
   !     DEGCM  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: degad, degcy, degsu

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     adsorbed
   IF (Cmad < 0.000001) THEN
      !       not enough to simulate - degrade all
      degad = Cmad
      Cmad = 0.0
   ELSE
      !       first order degradation
      degad = Cmad * Degcon
      Cmad = Cmad - degad
   END IF

   !     crystalline
   IF (Cmcy < 0.000001) THEN
      !       not enough to simulate - degrade all
      degcy = Cmcy
      Cmcy = 0.0
   ELSE
      !       first order degradation
      degcy = Cmcy * Degcon
      Cmcy = Cmcy - degcy
   END IF

   !     solution
   IF (Cmsu < 0.000001) THEN
      !       not enough to simulate - degrade all
      degsu = Cmsu
      Cmsu = 0.0
   ELSE
      !       first order degradation
      degsu = Cmsu * Degcon
      Cmsu = Cmsu - degsu
   END IF

   !     total chemical degradation for this layer - units are
   !     mass/area-day
   Degcm = degad + degcy + degsu

END SUBROUTINE degras


!     4.2(1).9.5.3

SUBROUTINE nonsv(Moistm, Soilm, Tcm, Xfix, Cmax, Xmax, Kf1, N1i, Lsno, Messu, Msgfl, Datim, N2i, &
      & Itmax, Cmid, Xst, Layid, Cmsu, Crv1fg, Ecnt, Xjct, Cmcy, Cmad)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate the adsorption/desorption of chemicals by the
   !     non-single value freundlich method

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Moistm
   REAL, INTENT(IN) :: Soilm
   REAL, INTENT(IN) :: Tcm
   REAL, INTENT(IN) :: Xfix
   REAL, INTENT(IN) :: Cmax
   REAL, INTENT(IN) :: Xmax
   REAL, INTENT(IN) :: Kf1
   REAL, INTENT(IN) :: N1i
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(IN) :: N2i
   INTEGER, INTENT(IN) :: Itmax
   CHARACTER(4), INTENT(IN), DIMENSION(5) :: Cmid
   REAL, INTENT(IN) :: Xst
   CHARACTER(4), INTENT(IN) :: Layid
   REAL, INTENT(INOUT) :: Cmsu
   INTEGER, INTENT(INOUT) :: Crv1fg
   INTEGER, INTENT(INOUT) :: Ecnt
   REAL, INTENT(INOUT) :: Xjct
   REAL, INTENT(OUT) :: Cmcy
   REAL, INTENT(INOUT) :: Cmad

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MOISTM - ???
   !     SOILM  - ???
   !     TCM    - ???
   !     XFIX   - ???
   !     CMAX   - ???
   !     XMAX   - ???
   !     KF1    - ???
   !     N1I    - ???
   !     LSNO   - line number in the opn sequence block of uci
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     N2I    - ???
   !     ITMAX  - ???
   !     CMID   - ???
   !     XST    - ???
   !     LAYID  - ???
   !     CMSU   - ???
   !     CRV1FG - ???
   !     ECNT   - ???
   !     XJCT   - ???
   !     CMCY   - ???
   !     CMAD   - ???
   !     DATIM  - date and time of day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: c, fixcap, kf2, maxad, maxsu, remcm, x, xdif

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL iter

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Moistm >= 0.001) THEN
      !       there is sufficient moisture for adsorption/desorption to
      !       occur

      !       determine the capacity of the soil to fix the
      !       chemical in mass/area
      fixcap = Xfix * Soilm * 1.0E-06

      IF (Tcm > fixcap) THEN
         !         there is more chemical than the fixed capacity, so
         !         determine where the surplus resides

         !         calculate the maximum soluble and adsorbed chemical -
         !         units are mass/area
         maxsu = Cmax * Moistm * 1.0E-06
         maxad = Xmax * Soilm * 1.0E-06

         !         determine if maximum adsorption capacity and solubility
         !         have been reached
         remcm = Tcm - maxad - maxsu

         IF (remcm >= 0.0) THEN
            !           maximum adsorption capacity and solubilty have been
            !           reached, so solution and adsorbed forms are at capacity;
            !           the remaining chemical is considered to be in the
            !           crystalline form
            Cmad = maxad
            Cmsu = maxsu
            Cmcy = remcm
            Crv1fg = 1
         ELSE
            !           total amount is less than amount needed to reach
            !           capacity.  therefore, no crystalline form exists and
            !           adsorption/desorption amounts must be determined from
            !           the freundlich isotherm
            Cmcy = 0.0

            !           make initial estimate of the freundlich value for
            !           chemical concentration in solution(c) - units are ppm in
            !           solution
            IF (Cmsu > 0.0) THEN
               !             use current concentration at the beginning of the
               !             interval
               c = Cmsu / Moistm * 1.0E06
            ELSE
               !             use maximum
               c = Cmax
            END IF

            IF (Crv1fg == 1) THEN
               !             curve #1 (solely adsorption) curve was used last
               !             use an iteration process to determine the freundlich
               !             equilibrium solution concentration (c) and adsorbed
               !             concentration (x) values on this curve
               CALL iter(Tcm, Moistm, Soilm, Kf1, N1i, Xfix, Itmax, Cmid, Layid, Lsno, Messu, &
                     & Msgfl, Datim, fixcap, c, Ecnt, x)

               IF (x < Xst) THEN
                  !               new estimate of the adsorbed concentration is less
                  !               than the freundlich concentration calculated for the
                  !               end of last interval so desorption should have taken
                  !               place using curve #2

                  !               locate junction of this curve #2 and curve #1
                  Xjct = Xst
                  Crv1fg = 0
                  xdif = Xjct - Xfix

                  !               recompute new freundlich k value
                  kf2 = ((Kf1 / xdif)**(N2i / N1i)) * xdif

                  !               use an iteration process to determine the equilibrium
                  !               solution concentration (c) and adsorbed concentration
                  !               (x) values on this curve
                  CALL iter(Tcm, Moistm, Soilm, kf2, N2i, Xfix, Itmax, Cmid, Layid, Lsno, Messu, &
                        & Msgfl, Datim, fixcap, c, Ecnt, x)
                  !               values are ok

               END IF
            ELSE
               !             curve #2 (branch off desorption/adsorption curve) was
               !             used last

               xdif = Xjct - Xfix

               !             calculate freundlich k for the equation for this curve
               kf2 = ((Kf1 / xdif)**(N2i / N1i)) * xdif

               !             use an iteration process to determine the equilibrium
               !             solution concentration (c) and adsorbed concentration
               !             (x) values on this curve
               CALL iter(Tcm, Moistm, Soilm, kf2, N2i, Xfix, Itmax, Cmid, Layid, Lsno, Messu, &
                     & Msgfl, Datim, fixcap, c, Ecnt, x)

               IF (x > Xjct) THEN
                  !               new estimate of the adsorbed concentration is more
                  !               than the concentration where curve #2 joins curve #1
                  !               solution chemical should have been adsorbed using
                  !               curve #1

                  !               use an iteration process to determine the equilibrium
                  !               solution concentration (c) and adsorbed concentration
                  !               (x) values on curve #1
                  CALL iter(Tcm, Moistm, Soilm, Kf1, N1i, Xfix, Itmax, Cmid, Layid, Lsno, Messu, &
                        & Msgfl, Datim, fixcap, c, Ecnt, x)

                  Crv1fg = 1
                  Xjct = -1.0E30
                  !               values are ok
               END IF
            END IF

            !           convert the freundlich isotherm concentration
            !           to mass/area units
            Cmad = x * Soilm * 1.0E-06
            IF (Cmad > Tcm) Cmad = Tcm
            Cmsu = Tcm - Cmad
         END IF
      ELSE
         !         there is insufficient chemical to fullfill the fixed
         !         capacity
         !         the fixed portion is part of the adsorbed phase
         Cmad = Tcm
         Cmcy = 0.0
         Cmsu = 0.0
         Crv1fg = 1
      END IF
   ELSE
      !       there is insufficient moisture for adsorption/desorption to
      !       occur
      maxad = Xmax * Soilm * 1.0E-06
      IF (Tcm > maxad) THEN
         Cmad = maxad
         Cmcy = Tcm - maxad
      ELSE
         Cmad = Tcm
         Cmcy = 0.0
      END IF
      Cmsu = 0.0
      Crv1fg = 1
   END IF

END SUBROUTINE nonsv


!     4.2(1).15.2.9

SUBROUTINE pesprt(Lev, Printu, Agmaid, Mfacta, Mfactb, Unitfg, Binu)
   USE hspf_scratch_cplpe, ONLY: &
         aps, &
         bflag, &
         datim, &
         gpspm, &
         ips, &
         lipssx, &
         lisdpx, &
         lps, &
         lsno, &
         messu, &
         msgfl, &
         npst, &
         peadfg, &
         pflag, &
         pscfx1, &
         pscfx2, &
         pscfx3, &
         pscfx4, &
         pscfx5, &
         pscfx6, &
         pssif, &
         pswcnt, &
         sdpsif, &
         sps, &
         totps, &
         tps, &
         ups
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, and
   !     produce printout

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   CHARACTER(8), INTENT(IN) :: Agmaid
   REAL, INTENT(IN) :: Mfacta
   REAL, INTENT(IN) :: Mfactb
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(INOUT) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     AGMAID - ???
   !     MFACTA - ???
   !     MFACTB - ???
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PEST2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, adfg, i, i0, i1, i2, i3, i5, j, l, latfg, n
   REAL, DIMENSION(59) :: aprint
   CHARACTER(8), DIMENSION(3) :: catmdep, ccflx3
   CHARACTER(8), DIMENSION(2) :: ccflx1, clifx2
   CHARACTER(8), DIMENSION(5) :: ccflx2, ccflx4, clifx1
   CHARACTER(256), DIMENSION(59) :: chead
   INTEGER, DIMENSION(59) :: clen
   INTEGER, DIMENSION(5) :: exdat
   REAL :: matdif, matin, padall, plipsd, plipss, plipst, ppopst, psopst, psosd, pssto, psstos, &
         & total
   REAL, DIMENSION(3) :: padtot, pcflx3, pcflx5, pcflx6, pstat
   REAL, DIMENSION(2) :: pcflx1, plifx2
   REAL, DIMENSION(5) :: pcflx2, pcflx4, plifx1
   CHARACTER(20) :: pestname
   CHARACTER(11), DIMENSION(3) :: phase
   CHARACTER(8) :: unitid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL balchk, binhed, binrec, exdate, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i5 = 5

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   phase(1) = "CRYSTALLINE"
   phase(2) = "ADSORBED"
   phase(3) = "SOLUTION"
   catmdep(1) = "DRY"
   catmdep(2) = "WET"
   catmdep(3) = "TOTAL"
   clifx1(1) = "SLIPSS"
   clifx1(2) = "ULIPSS"
   clifx1(3) = "ILIPSS"
   clifx1(4) = "LLIPSS"
   clifx1(5) = "ALIPSS"
   clifx2(1) = "SDLPSY"
   clifx2(2) = "SDLPSA"
   ccflx2(1) = "SOPSS"
   ccflx2(2) = "SPPSS"
   ccflx2(3) = "UPPSS"
   ccflx2(4) = "IIPSS"
   ccflx2(5) = "IOPSS"
   ccflx3(1) = "LPPSS"
   ccflx3(2) = "LDPPSS"
   ccflx3(3) = "AOPSS"
   ccflx1(1) = "SDPSY"
   ccflx1(2) = "SDPSA"
   ccflx4(1) = "SDEGPS"
   ccflx4(2) = "UDEGPS"
   ccflx4(3) = "LDEGPS"
   ccflx4(4) = "ADEGPS"
   ccflx4(5) = "TDEGPS"

   IF (Unitfg == 1) THEN
      !       english
      unitid = "   LB/AC"
   ELSE
      !       metric
      unitid = "   KG/HA"
   END IF

   IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** PEST ***")
   END IF

   DO l = 1, NPst
      acnt = 0
      WRITE(pestname, 99003)(GPspm(j, l), j = 1, 5)
      99003 FORMAT(5A4)
      pestname = adjustl(pestname)
      pestname = trim(pestname) // " - "
      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         !         print headings on unit printu
         WRITE(Printu, 99002)(GPspm(j, l), j = 1, 5)
         99002 FORMAT(/, " --->", 5A4)
         WRITE(Printu, 99004) Agmaid
         99004 FORMAT(" ", "STATE VARIABLES   ", a8)
         WRITE(Printu, 99005)
         99005 FORMAT(/, "     STORAGES BY LAYER", 18X, "CRYSTALLINE", 12X, "ADSORBED", 12X, &
               & "SOLUTION", 14X, "TOTALS")
      END IF

      CALL trnvec(i3, SPs(1, l), Mfacta, Mfactb, pstat)
      total = pstat(1) + pstat(2) + pstat(3)
      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99006) pstat, total
         99006 FORMAT(" ", 6X, "SURFACE LAYER", 11X, 4(10X, f10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pstat(i)
            chead(acnt) = trim(pestname) // phase(i)
            chead(acnt) = trim(chead(acnt)) // " - SURFACE LAYER"
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = total
         chead(acnt) = trim(pestname) // "TOTAL - SURFACE LAYER"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      CALL trnvec(i3, UPs(1, l), Mfacta, Mfactb, pstat)
      total = pstat(1) + pstat(2) + pstat(3)
      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99007) pstat, total
         99007 FORMAT(" ", 6X, "UPPER PRINCIPAL", 9X, 4(10X, f10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pstat(i)
            chead(acnt) = trim(pestname) // phase(i)
            chead(acnt) = trim(chead(acnt)) // " - UPPER PRINCIPAL"
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = total
         chead(acnt) = trim(pestname) // "TOTAL - UPPER PRINCIPAL"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      pstat(1) = IPs(l) * Mfacta + Mfactb
      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99008) pstat(1), pstat(1)
         99008 FORMAT(" ", 6X, "UPPER TRANSITORY(INTER) ", 40X, 2(10X, f10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pstat(1)
         chead(acnt) = trim(pestname) // phase(1)
         chead(acnt) = trim(chead(acnt)) // " - UPPER TRANSITORY"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = pstat(1)
         chead(acnt) = trim(pestname) // "TOTAL - UPPER TRANSITORY"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      CALL trnvec(i3, LPs(1, l), Mfacta, Mfactb, pstat)
      total = pstat(1) + pstat(2) + pstat(3)
      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99009) pstat, total
         99009 FORMAT(" ", 6X, "LOWER LAYER", 13X, 4(10X, f10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pstat(i)
            chead(acnt) = trim(pestname) // phase(i)
            chead(acnt) = trim(chead(acnt)) // " - LOWER LAYER"
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = total
         chead(acnt) = trim(pestname) // "TOTAL - LOWER LAYER"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      CALL trnvec(i3, APs(1, l), Mfacta, Mfactb, pstat)
      total = pstat(1) + pstat(2) + pstat(3)
      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99010) pstat, total
         99010 FORMAT(" ", 6X, "ACTIVE GROUNDWATER", 6X, 4(10X, f10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pstat(i)
            chead(acnt) = trim(pestname) // phase(i)
            chead(acnt) = trim(chead(acnt)) // " - ACTIVE GW"
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = total
         chead(acnt) = trim(pestname) // "TOTAL - ACTIVE GW"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      CALL trnvec(i3, TPs(1, l), Mfacta, Mfactb, pstat)
      total = pstat(1) + pstat(2) + pstat(3)
      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99011) pstat, total
         99011 FORMAT(/, 7X, "TOTALS", 18X, 4(10X, f10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pstat(i)
            chead(acnt) = trim(pestname) // phase(i)
            chead(acnt) = trim(chead(acnt)) // " - TOTALS"
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = total
         chead(acnt) = trim(pestname) // "TOTAL - TOTALS"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99012) Agmaid
         99012 FORMAT(/, 3X, "FLUXES", 12X, a8)
      END IF

      latfg = 0
      adfg = 0
      DO i = 1, 3
         DO n = 1, 5
            IF (LIpssx(n, i) >= 1) latfg = 1
         END DO
         DO n = 1, 2
            IF (LIsdpx(n, i) >= 1) latfg = 1
         END DO

         n = 6 * (l - 1) + 2 * (i - 1) + 1
         IF ((PEadfg(j)/=0) .OR. (PEadfg(j + 1)/=0)) adfg = 1
      END DO

      padall = 0.0
      IF (adfg == 1) THEN
         DO i = 1, 3
            n = 6 * (l - 1) + 2 * (i - 1) + 1
            IF (PEadfg(n)/=0) THEN
               pcflx5(i) = PScfx5(l, i, Lev) * Mfacta
            ELSE
               pcflx5(i) = 0.0
            END IF
            IF (PEadfg(n + 1)/=0) THEN
               pcflx6(i) = PScfx6(l, i, Lev) * Mfacta
            ELSE
               pcflx6(i) = 0.0
            END IF
            padtot(i) = pcflx5(i) + pcflx6(i)
            padall = padall + padtot(i)
         END DO

         IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
            WRITE(Printu, 99013)
            99013 FORMAT("     ATMOSPHERIC DEPOSITION    <--------CRYSTALLINE", &
                  &"---------><----------ADSORBED----------><----------", "SOLUTION---------->")
            WRITE(Printu, 99014)
            99014 FORMAT(31X, "       DRY       WET     TOTAL       DRY", &
                  &"       WET     TOTAL       DRY       WET     TOTAL")
            WRITE(Printu, 99015) pcflx5(1), pcflx6(1), padtot(1), pcflx5(2), pcflx6(2), padtot(2) &
                  & , pcflx5(3), pcflx6(3), padtot(3)
            99015 FORMAT(31X, 9(1PE10.3))
         END IF
         IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
            DO i = 1, 3
               DO j = 1, 3
                  acnt = acnt + 1
                  IF (j == 1) THEN
                     aprint(acnt) = pcflx5(i)
                  ELSE IF (j == 2) THEN
                     aprint(acnt) = pcflx6(i)
                  ELSE IF (j == 3) THEN
                     aprint(acnt) = padtot(i)
                  END IF
                  chead(acnt) = trim(pestname) // "ATMOSPHERIC DEPOSITION - "
                  chead(acnt) = trim(chead(acnt)) // phase(i)
                  chead(acnt) = trim(chead(acnt)) // " - "
                  chead(acnt) = trim(chead(acnt)) // catmdep(j)
                  clen(acnt) = len_trim(chead(acnt))
               END DO
            END DO
         END IF

      END IF

      plipst = 0.0
      IF (latfg == 1) THEN
         !         lateral inflows to print
         plipss = 0.0
         plipsd = 0.0
         DO n = 1, 5
            plifx1(n) = PSsif(n, l, Lev) * Mfacta
            plipss = plipss + plifx1(n)
            plipst = plipst + plifx1(n)
         END DO
         DO n = 1, 2
            plifx2(n) = SDpsif(n, l, Lev) * Mfacta
            plipsd = plipsd + plifx2(n)
            plipst = plipst + plifx2(n)
         END DO

         IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
            WRITE(Printu, 99016)
            99016 FORMAT("     LATERAL INFLOWS           <------------", &
                  &"-------------SOLUTION------------------------->", &
                  &"<---------ON SEDIMENT-------->     TOTAL")
            WRITE(Printu, 99017)
            99017 FORMAT(31X, "   SURFACE     UPPER INTERFLOW     LOWER", &
                  &" ACTIVE GW     TOTAL     CRYST  ADSORBED     TOTAL")
            WRITE(Printu, 99018)
            99018 FORMAT(31X, "    SLIPSS    ULIPSS    ILIPSS    LLIPSS", &
                  &"    ALIPSS    TLIPSS    SDLPSY    SDLPSA    SDLPST", "    TLIPST")
            WRITE(Printu, 99019) plifx1, plipss, plifx2, plipsd, plipst
            99019 FORMAT(31X, 1P10E10.3, /)
         END IF
         IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
            DO i = 1, 5
               acnt = acnt + 1
               aprint(acnt) = plifx1(i)
               chead(acnt) = trim(pestname) // clifx1(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            acnt = acnt + 1
            aprint(acnt) = plipss
            chead(acnt) = trim(pestname) // "TLIPSS"
            clen(acnt) = len_trim(chead(acnt))
            DO i = 1, 2
               acnt = acnt + 1
               aprint(acnt) = plifx2(i)
               chead(acnt) = trim(pestname) // clifx2(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            acnt = acnt + 1
            aprint(acnt) = plipsd
            chead(acnt) = trim(pestname) // "SDLPST"
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = plipst
            chead(acnt) = trim(pestname) // "TLIPST"
            clen(acnt) = len_trim(chead(acnt))
         END IF
      END IF

      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99020)
         99020 FORMAT(5X, "OUTFLOWS IN SOLUTION", 6X, &
               &"<--SURFACE LAYER---><-UPPER LAYER PRIN-> INTERFLOW", 10X, &
               & "<---LOWER LAYER---->", 9X, "GROUNDWATER")
         WRITE(Printu, 99021)
         99021 FORMAT(" ", 30X, "   OUTFLOW      PERC      PERC  TO TRANS", "   OUTFLOW", 16X, &
               &"PERC DEEP PERC", 13X, "OUTFLOW")
         WRITE(Printu, 99022)
         99022 FORMAT(" ", 35X, "SOPSS     SPPSS     UPPSS     IIPSS", "     IOPSS", 15X, &
               &"LPPSS    LDPPSS", 15X, "AOPSS")
      END IF

      CALL trnvec(i5, PScfx2(1, l, Lev), Mfacta, Mfactb, pcflx2)

      CALL trnvec(i3, PScfx3(1, l, Lev), Mfacta, Mfactb, pcflx3)

      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99023) pcflx2, pcflx3
         99023 FORMAT(" ", 30X, 1P5E10.3, 10X, 1P2E10.3, 10X, 1PE10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = pcflx2(i)
            chead(acnt) = trim(pestname) // ccflx2(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pcflx3(i)
            chead(acnt) = trim(pestname) // ccflx3(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF

      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99024)
         99024 FORMAT(/, "     OTHER OUTFLOWS", 12X, "-SEDIMENT ASSOCIATED OUTFLOW--", 10X, &
               &"<--TOTAL OUTFLOW--->")
         WRITE(Printu, 99025)
         99025 FORMAT(" ", 32X, "CRYSTALL  ADSORBED     TOTAL", 11X, "FROM SURF  FROM PLS")
         WRITE(Printu, 99026)
         99026 FORMAT(" ", 35X, "SDPSY     SDPSA    SOSDPS", 14X, "SOPEST    POPEST")
      END IF

      CALL trnvec(i2, PScfx1(1, l, Lev), Mfacta, Mfactb, pcflx1)

      psosd = pcflx1(1) + pcflx1(2)
      psopst = psosd + pcflx2(1)
      ppopst = psopst + pcflx2(5) + pcflx3(3)

      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99027) pcflx1, psosd, psopst, ppopst
         99027 FORMAT(" ", 30X, 1P3E10.3, 10X, 1P2E10.3)

         WRITE(Printu, 99028)
         99028 FORMAT(" ", 4X, "DEGRADATION BY LAYER", 19X, "SURFACE", 10X, "UPPER PRIN", 15X, &
               "LOWER", &
               & 11X, "ACTIVE GW", 15X, "TOTAL")
         WRITE(Printu, 99029)
         99029 FORMAT(" ", 44X, "SDEGPS", 14X, "UDEGPS", 14X, "LDEGPS", 14X, "ADEGPS", 14X, &
               "TDEGPS")
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcflx1(i)
            chead(acnt) = trim(pestname) // ccflx1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = psosd
         chead(acnt) = trim(pestname) // "SOSDPS"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = psopst
         chead(acnt) = trim(pestname) // "SOPEST"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = ppopst
         chead(acnt) = trim(pestname) // "POPEST"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      CALL trnvec(i5, PScfx4(1, l, Lev), Mfacta, Mfactb, pcflx4)

      IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
         WRITE(Printu, 99030) pcflx4
         99030 FORMAT(" ", 30X, 5(10X, 1PE10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = pcflx4(i)
            chead(acnt) = trim(pestname) // ccflx4(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF

      !       pesticide balance check and report

      !       convert storages to external units for balance
      psstos = TOtps(l, Lev) * Mfacta + Mfactb
      pssto = TOtps(l, 1) * Mfacta + Mfactb

      !       find the net output of pesticide from the pls
      matin = padall + plipst
      matdif = matin - (ppopst + pcflx4(5) + pcflx3(2))

      j = 1
      CALL balchk(j, LSno, DAtim, MEssu, Printu, MSgfl, psstos, pssto, matin, matdif, unitid, i1, &
            & PSwcnt(5))

      IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
         !         write binary output
         CALL exdate(DAtim, exdat)
         IF (BFlag(9) > 0) THEN
            !           at start of run, write the header
            !           WRITE (BINU) I0,'PERLND  ',LSNO,'PEST    ',
            !    1            (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
            CALL binhed(Binu, "PERLND  ", LSno, "PEST    ", acnt, clen, chead)
            !           set bflag to negative to not write headers anymore
            BFlag(9) = -BFlag(9)
         END IF
         !         WRITE (BINU) I1,'PERLND  ', LSNO,'PEST    ',UNITFG,
         !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
         CALL binrec(Binu, "PERLND  ", LSno, "PEST    ", Unitfg, Lev, exdat, acnt, aprint)
      END IF

   END DO

END SUBROUTINE pesprt


!     4.2(1).14.6

SUBROUTINE pestpb
   USE hspf_scratch_cplpe, ONLY: &
         adegfp, &
         degps, &
         ivl1, &
         ldegfp, &
         npst, &
         osdpsx, &
         peaddr, &
         peaddx, &
         peadep, &
         peadpx, &
         peadwt, &
         peadwx, &
         popsfp, &
         popst, &
         sdegfp, &
         sdps, &
         sdpsfp, &
         sopest, &
         sopsfp, &
         sosdps, &
         sspss, &
         sspssx, &
         tdegfp, &
         topsfp, &
         topst, &
         tspss, &
         tspssx, &
         udegfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section PEST.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PEST2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j, l

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section pest
   DO l = 1, NPst
      DO j = 1, 2
         IF (SDpsfp(j, l) >= 1) PAd(SDpsfp(j, l) + IVl1) = SDps(j, l)
      END DO

      DO j = 1, 5
         IF (TSpssx(j, l) >= 1) PAd(TSpssx(j, l) + IVl1) = TSpss(j, l)
      END DO

      DO j = 1, 3
         IF (SSpssx(j, l) >= 1) PAd(SSpssx(j, l) + IVl1) = SSpss(j, l)

         IF (PEaddx(l, j) >= 1) PAd(PEaddx(l, j) + IVl1) = PEaddr(l, j)

         IF (PEadwx(l, j) >= 1) PAd(PEadwx(l, j) + IVl1) = PEadwt(l, j)
         IF (PEadpx(l, j) >= 1) PAd(PEadpx(l, j) + IVl1) = PEadep(l, j)
      END DO

      IF (SDegfp(l) >= 1) PAd(SDegfp(l) + IVl1) = DEgps(1, l)

      IF (UDegfp(l) >= 1) PAd(UDegfp(l) + IVl1) = DEgps(2, l)

      IF (LDegfp(l) >= 1) PAd(LDegfp(l) + IVl1) = DEgps(3, l)

      IF (ADegfp(l) >= 1) PAd(ADegfp(l) + IVl1) = DEgps(4, l)

      IF (TDegfp(l) >= 1) PAd(TDegfp(l) + IVl1) = DEgps(5, l)

      IF (OSdpsx(l) >= 1) PAd(OSdpsx(l) + IVl1) = SOsdps(l)

      IF (SOpsfp(l) >= 1) PAd(SOpsfp(l) + IVl1) = SOpest(l)

      IF (POpsfp(l) >= 1) PAd(POpsfp(l) + IVl1) = POpst(l)

      IF (TOpsfp(l) >= 1) PAd(TOpsfp(l) + IVl1) = TOpst(l)

   END DO

END SUBROUTINE pestpb


!     4.2(1).13.9

SUBROUTINE pestpt
   USE hspf_scratch_cplpe, ONLY: &
         aps, &
         apsfp, &
         ips, &
         ipsfp, &
         ivl1, &
         lps, &
         lpsfp, &
         npst, &
         sps, &
         spsfp, &
         totpst, &
         tpesfp, &
         tps, &
         tpsfp, &
         tpst, &
         tpstfp, &
         ups, &
         upsfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section PEST.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PEST2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j, l

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section pest
   DO l = 1, NPst
      DO j = 1, 3
         IF (SPsfp(j, l) >= 1) PAd(SPsfp(j, l) + IVl1) = SPs(j, l)

         IF (UPsfp(j, l) >= 1) PAd(UPsfp(j, l) + IVl1) = UPs(j, l)

         IF (LPsfp(j, l) >= 1) PAd(LPsfp(j, l) + IVl1) = LPs(j, l)

         IF (APsfp(j, l) >= 1) PAd(APsfp(j, l) + IVl1) = APs(j, l)

         IF (TPsfp(j, l) >= 1) PAd(TPsfp(j, l) + IVl1) = TPs(j, l)
      END DO

      DO j = 1, 5
         IF (TPesfp(j, l) >= 1) PAd(TPesfp(j, l) + IVl1) = TPst(j, l)
      END DO

      IF (IPsfp(l) >= 1) PAd(IPsfp(l) + IVl1) = IPs(l)

      IF (TPstfp(l) >= 1) PAd(TPstfp(l) + IVl1) = TOtpst(l)

   END DO

END SUBROUTINE pestpt


!     4.2(1).9.5

SUBROUTINE pstrxn(Lsno, Dayfg, Messu, Msgfl, Datim, Tmp, Moistm, Soilm, Layid, Adopfg, Itmxps, &
      & Gpspm, Pspm, Pswcnt, Psecnt, Crv1fg, Xjct, Xst, Pst, Degps)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform reactions on pesticide

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(IN) :: Tmp
   REAL, INTENT(IN) :: Moistm
   REAL, INTENT(IN) :: Soilm
   CHARACTER(4), INTENT(IN) :: Layid
   INTEGER, INTENT(IN) :: Adopfg
   INTEGER, INTENT(IN) :: Itmxps
   REAL, INTENT(IN), DIMENSION(8) :: Gpspm
   REAL, INTENT(IN), DIMENSION(8) :: Pspm
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Pswcnt
   INTEGER, INTENT(INOUT), DIMENSION(1) :: Psecnt
   INTEGER, INTENT(INOUT) :: Crv1fg
   REAL, INTENT(INOUT) :: Xjct
   REAL, INTENT(INOUT) :: Xst
   REAL, INTENT(INOUT), DIMENSION(3) :: Pst
   REAL, INTENT(OUT) :: Degps

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LSNO   - line number in the opn sequence block of uci
   !     DAYFG  - flag for first day or day change
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     TMP    - ???
   !     MOISTM - ???
   !     SOILM  - ???
   !     LAYID  - ???
   !     ADOPFG - ???
   !     ITMXPS - ???
   !     GPSPM  - ???
   !     PSPM   - ???
   !     PSWCNT - ???
   !     PSECNT - ???
   !     CRV1FG - ???
   !     XJCT   - ???
   !     XST    - ???
   !     PST    - ???
   !     DEGPS  - ???
   !     DATIM  - date and time of day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: adsps, cmax, degcon, desps, frac, kadps, kdsps, kf1, n1i, n2i, psad, pscy, pssu, tfrac, &
         & thadps, thdsps, tps, tpsad, tpssu, xfix, xmax
   CHARACTER(4) :: chstr, ctmp
   CHARACTER(1), DIMENSION(4) :: chstr1
   CHARACTER(1), DIMENSION(20) :: chstr2
   INTEGER :: i20, i4, m, sclu, sgrp
   CHARACTER(4), DIMENSION(5) :: pestid

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(pestid, chstr2)
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL degras, firord, nonsv, omsg, omstc, omstd, omsti, omstr, sv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   i20 = 20
   sclu = 309
   !     assign values to local storage, where necessary
   !     general parameters
   DO m = 1, 5
      WRITE(ctmp, 99001) Gpspm(m)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(a4)
      pestid(m) = ctmp
   END DO

   thdsps = Gpspm(6)
   thadps = Gpspm(7)
   cmax = Gpspm(8)

   !     layer-specific parameters
   kdsps = Pspm(1)
   kadps = Pspm(2)
   xfix = Pspm(3)
   xmax = Pspm(4)
   kf1 = Pspm(5)
   n1i = Pspm(6)
   n2i = Pspm(7)
   degcon = Pspm(8)

   !     storages
   pscy = Pst(1)
   psad = Pst(2)
   pssu = Pst(3)

   !     total pesticide forms in this layer
   tps = psad + pscy + pssu

   IF (tps > 0.001) THEN
      !       there is significant pesticide to react
      !       adsorb/desorb pesticide

      !       casentry adopfg
      SELECT CASE (Adopfg)
      CASE (1)
      CASE (2)

         !         case 2
         !           adsorb/desorb pesticide by the single value freundlich
         !           method
         !           with this method the adsorption/desorption is
         !           instantaneous and is done every interval for pesticide.
         CALL sv(Moistm, Soilm, tps, xfix, cmax, xmax, kf1, n1i, Lsno, Messu, Msgfl, Datim, &
               & Itmxps, pestid, Layid, pssu, Psecnt(1), pscy, psad)
         GOTO 100
      CASE (3)

         !         case 3
         !           adsorb/desorb pesticide by the non-single value freundlich
         !           method
         !           with this method the adsorption/desorption is also
         !           instantaneous and is done every interval for pesticide
         CALL nonsv(Moistm, Soilm, tps, xfix, cmax, xmax, kf1, n1i, Lsno, Messu, Msgfl, Datim, &
               & n2i, Itmxps, pestid, Xst, Layid, pssu, Crv1fg, Psecnt(1), Xjct, pscy, psad)
         Xst = psad
         GOTO 100
      END SELECT

      !         case 1
      !           adsorb/desorb pesticide by first order kinetics
      !           with this method the adsorption/desorption fluxes are
      !           calculated every interval for pesticides
      CALL firord(Tmp, Moistm, kdsps, kadps, thdsps, thadps, pssu, psad, adsps, desps)

      !           initialize the fraction used to change any negative
      !           storages that may have been computed; frac also acts as
      !           a flag indicating negative storages were calculated when
      !           < 1.0
      frac = 1.0

      !           calculate temporary adsorbed pesticide in storage
      tpsad = psad + adsps - desps

      IF (tpsad < 0.0) THEN
         !             negative storage value is unrealistic
         !             calculate that fraction of the flux that is
         !             needed to make the storage zero
         frac = psad / (psad - tpsad)

         !             write a warning that the adsorbed value of pesticide
         !             had to be fixed up so that it did not go negative

         CALL omstd(Datim)
         CALL omsti(Lsno)
         CALL omstc(i20, chstr2)
         CALL omstr(frac)
         CALL omstr(psad)
         CALL omstr(tpsad)
         CALL omstr(adsps)
         CALL omstr(desps)
         chstr = Layid
         CALL omstc(i4, chstr1)
         sgrp = 1
         CALL omsg(Messu, Msgfl, sclu, sgrp, Pswcnt(3))
      END IF

      !           calculate temporary solution pesticide in storage
      tpssu = pssu - adsps + desps

      IF (tpssu < 0.0) THEN
         !             negative storage value is unrealistic
         !             calculate that fraction of the flux that is
         !             needed to make the storage zero
         tfrac = pssu / (pssu - tpssu)

         !             write a warning that the solution value of pesticide
         !             had to be fixed up so that it did not go negative

         CALL omstd(Datim)
         CALL omsti(Lsno)
         CALL omstc(i20, chstr2)
         CALL omstr(frac)
         CALL omstr(pssu)
         CALL omstr(tpssu)
         CALL omstr(adsps)
         CALL omstr(desps)
         chstr = Layid
         CALL omstc(i4, chstr1)
         sgrp = 2
         CALL omsg(Messu, Msgfl, sclu, sgrp, Pswcnt(4))

         !             keep the smallest fraction; the smallest fraction
         !             of the fluxes will make all the storages either zero
         !             or positive
         IF (tfrac < frac) frac = tfrac
      END IF

      IF (frac >= 1.0) THEN
         !             no storages would have gone negative; use the
         !             temporary values
         psad = tpsad
         pssu = tpssu
      ELSE
         !             at least one of the storages has gone negative
         !             use frac to adjust the fluxes to make all the storages
         !             zero or positive
         frac = frac * 0.99
         adsps = adsps * frac
         desps = desps * frac

         !             recalculate the storages
         psad = psad + adsps - desps
         pssu = pssu + desps - adsps
      END IF

      !       end case

   END IF

   100 IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      !       degrade pesticide
      CALL degras(degcon, psad, pscy, pssu, Degps)
   ELSE
      Degps = 0.0
   END IF

   !     re-assign storages to "permanent" array
   Pst(1) = pscy
   Pst(2) = psad
   Pst(3) = pssu

END SUBROUTINE pstrxn


!     4.2(1).15.1.6

SUBROUTINE pstacc(Frmrow, Torow)
   USE hspf_scratch_cplpe, ONLY: &
         npst, &
         pscfx1, &
         pscfx2, &
         pscfx3, &
         pscfx4, &
         pscfx5, &
         pscfx6, &
         pssif, &
         sdpsif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section pest

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PEST2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i2, i3, i5, l

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i3 = 3
   i5 = 5
   DO l = 1, NPst
      CALL accvec(i2, PScfx1(1, l, Frmrow), PScfx1(1, l, Torow))

      CALL accvec(i5, PScfx2(1, l, Frmrow), PScfx2(1, l, Torow))

      CALL accvec(i3, PScfx3(1, l, Frmrow), PScfx3(1, l, Torow))

      CALL accvec(i5, PScfx4(1, l, Frmrow), PScfx4(1, l, Torow))

      DO i = 1, 5
         PSsif(i, l, Torow) = PSsif(i, l, Torow) + PSsif(i, l, Frmrow)
      END DO

      DO i = 1, 2
         SDpsif(i, l, Torow) = SDpsif(i, l, Torow) + SDpsif(i, l, Frmrow)
      END DO

      DO i = 1, 3
         PScfx5(l, i, Torow) = PScfx5(l, i, Torow) + PScfx5(l, i, Frmrow)
         PScfx6(l, i, Torow) = PScfx6(l, i, Torow) + PScfx6(l, i, Frmrow)
      END DO

   END DO

END SUBROUTINE pstacc


!     4.2(1).15.3.6

SUBROUTINE pstrst(Lev)
   USE hspf_scratch_cplpe, ONLY: &
         npst, &
         pscfx1, &
         pscfx2, &
         pscfx3, &
         pscfx4, &
         pscfx5, &
         pscfx6, &
         pssif, &
         sdpsif, &
         totps
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables
   !     used in material balance check for section pest

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PEST2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i2, i3, i5, l

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i3 = 3
   i5 = 5
   !     set flux accumulators to zero

   DO l = 1, NPst

      CALL setvec(i5, 0.0, PSsif(1, l, Lev))

      CALL setvec(i2, 0.0, SDpsif(1, l, Lev))

      CALL setvec(i2, 0.0, PScfx1(1, l, Lev))

      CALL setvec(i5, 0.0, PScfx2(1, l, Lev))

      CALL setvec(i3, 0.0, PScfx3(1, l, Lev))

      CALL setvec(i5, 0.0, PScfx4(1, l, Lev))

      DO i = 1, 3
         PScfx5(i, l, Lev) = 0.0
         PScfx6(i, l, Lev) = 0.0
      END DO

      !       keep storage in state variable used for
      !       material balance check

      TOtps(l, Lev) = TOtps(l, 1)

   END DO

END SUBROUTINE pstrst
