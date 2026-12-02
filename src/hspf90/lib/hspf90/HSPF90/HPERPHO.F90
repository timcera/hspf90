SUBROUTINE pphos
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         file => crinv2_file, &
         outlev => crinv2_outlev
   USE hspf_scratch_cplph, ONLY: &
         akplpm, &
         ap, &
         apdfc, &
         appm, &
         apuptm, &
         bivlp, &
         bnump, &
         civlp, &
         cnump, &
         crpdat, &
         crpday, &
         crpfrc, &
         delt60, &
         forpfg, &
         gppm, &
         ip, &
         kplp, &
         lkplpm, &
         lp, &
         lpdfc, &
         lppm, &
         lpuptm, &
         lsno, &
         messu, &
         msgfl, &
         ncrp, &
         nday, &
         nitrfg, &
         nuptfg, &
         pcfx6, &
         pcfx7, &
         pecnt, &
         pestfg, &
         phacnm, &
         phadfg, &
         phafxm, &
         phofg, &
         phoif, &
         pswcnt, &
         puptfg, &
         puptfm, &
         puptg, &
         pwcnt, &
         pyldpm, &
         skplpm, &
         soild, &
         soilm, &
         sp, &
         spdfc, &
         sppm, &
         spuptm, &
         totpho, &
         tp, &
         tpdfc, &
         tpho, &
         ukplpm, &
         up, &
         updfc, &
         uppm, &
         upuptm, &
         uunits, &
         vputfg, &
         wiltpt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section phos

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHOS1 + + +

   !  + + + SAVES + + +
   REAL, SAVE :: toler

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(60) :: headg
   INTEGER :: i, i0, i00, i1, i2, i2a, i2b, i3, i4, i4a, i4b, k, l, n, retcod, sclu, sgrp
   REAL, DIMENSION(1) :: ipx
   REAL :: r0, sumfrc

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA toler/1.0E-5/

   !  + + + EXTERNALS + + +
   EXTERNAL cyldpm, firstp, itable, mdatbl, omsg, omsti, omstr, plntpm, rtable, soldat, storge, &
         & svalp, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 311

   i00 = 0
   i0 = 0
   r0 = 0.0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4

   IF (OUtlev > 1) THEN
      !       processing section message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION PHOS")
   END IF

   !     initialize month-data input
   i = 48
   CALL zipr(i, r0, PHafxm)
   CALL zipr(i, r0, PHacnm)

   !     initialize atmospheric deposition fluxes
   i = 20
   CALL zipr(i, r0, PCfx7)
   CALL zipr(i, r0, PCfx6)

   !     initialize yield-based plant uptake fluxes and targets
   SPdfc = 0.0
   UPdfc = 0.0
   LPdfc = 0.0
   APdfc = 0.0
   TPdfc = 0.0
   i = 4
   CALL zipr(i, r0, PUptg)

   !     initialize special action accumulators
   i = 15
   CALL zipr(i, r0, PHoif)

   MSgfl = FIle(15)

   !     warning and error message offsets and counter initialization
   PWcnt(1) = 0
   PWcnt(2) = 0
   PWcnt(3) = 0
   PWcnt(4) = 0
   PWcnt(5) = 0
   PWcnt(6) = 0
   PEcnt(1) = 0

   !     heading for printing out total storages in surface, upper,
   !     lower, and active groundwater layers
   headg = "      ORGP      P4AD      P4SU       PLTP"

   IF (PEstfg == 0 .AND. NItrfg == 0) THEN
      !       read in pesticide warning counts, because some of those
      !       warnings are also used by phos
      PSwcnt(1) = 0
      PSwcnt(2) = 0
      PSwcnt(3) = 0
      PSwcnt(4) = 0
      PSwcnt(5) = 0
      PSwcnt(6) = 0

      !       read in soil data - table type soil-data
      CALL soldat(UUnits, SOilm, SOild)
   END IF

   !     table-type phos-flags
   i2a = 131
   i4a = 6
   CALL itable(i2a, i1, i4a, UUnits, PHofg)

   !     get atmospheric deposition flags - table-type phos-ad-flags
   i2a = 132
   i4a = 8
   CALL itable(i2a, i1, i4a, UUnits, PHadfg)

   !     read in month-data tables where necessary
   DO i = 1, 2
      DO l = 1, 2
         n = 4 * (i - 1) + 2 * (l - 1) + 1
         IF (PHadfg(n) > 0) THEN
            !           monthly flux must be read
            CALL mdatbl(PHadfg(n), PHafxm(1, i, l), retcod)
            !           convert units to internal - not done by MDATBL
            !           from lb/ac.day to lb/ac.ivl or from kg/ha.day to kg/ha.ivl
            DO k = 1, 12
               PHafxm(k, i, l) = PHafxm(k, i, l) * DElt60 / 24.0
            END DO
         END IF
         IF (PHadfg(n + 1) > 0) THEN
            !           monthly ppn conc must be read
            CALL mdatbl(PHadfg(n + 1), PHacnm(1, i, l), retcod)
            !           convert units to internal - not done by MDATBL
            IF (UUnits == 1) THEN
               !             convert from mg/l to lb/ac.in
               DO k = 1, 12
                  PHacnm(k, i, l) = PHacnm(k, i, l) * 0.226635
               END DO
            ELSE IF (UUnits == 2) THEN
               !             convert from mg/l to kg/ha.in
               DO k = 1, 12
                  PHacnm(k, i, l) = PHacnm(k, i, l) * 0.01
               END DO
            END IF
         END IF
      END DO
   END DO

   IF (PUptfg == 0) THEN
      !       get plant uptake parameters
      i2a = 133
      i2b = 134
      CALL plntpm(MEssu, VPutfg, i2a, UUnits, DElt60, OUtlev, i2b, KPlp, SKplpm, UKplpm, LKplpm, &
            & AKplpm)
   ELSE IF (PUptfg == 1) THEN
      !       get yield-based plant uptake parameters

      !       get phosphorus parameters - table-type phos-yield
      i2a = 139
      i4a = 2
      CALL rtable(i2a, i1, i4a, UUnits, PYldpm)

      !         get crop and soil parameters
      IF ((NItrfg == 0) .OR. (NUptfg/=1)) CALL cyldpm(MEssu, MSgfl, UUnits, OUtlev, NDay, SOild, &
            & ECount, WIltpt, NCrp, CRpdat, CRpday, CRpfrc)

      !       get monthly total uptake fractions - table-type mon-pupt-fr1
      i2a = 140
      i4a = 12
      CALL rtable(i2a, i1, i4a, UUnits, PUptfm)

      !       check fractions for consistency
      sumfrc = 0.0
      DO i = 1, 12
         sumfrc = sumfrc + PUptfm(i)
      END DO
      IF (abs(sumfrc - 1.0) > toler) THEN
         !         error - fractions must sum to unity
         CALL omsti(LSno)
         CALL omstr(sumfrc)
         sgrp = 4
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF

      !       get monthly layer uptake fractions - table-type mon-pupt-fr2
      i2a = 141
      i4a = 12
      CALL rtable(i2a, i1, i4a, UUnits, SPuptm)
      CALL rtable(i2a, i2, i4a, UUnits, UPuptm)
      CALL rtable(i2a, i3, i4a, UUnits, LPuptm)
      CALL rtable(i2a, i4, i4a, UUnits, APuptm)

      !       check each month that fractions sum to unity
      DO i = 1, 12
         sumfrc = SPuptm(i) + UPuptm(i) + LPuptm(i) + APuptm(i)
         IF ((abs(sumfrc - 1.0) > toler) .AND. (PUptfm(i) > 0.0)) THEN
            !           error - fractions don't sum to unity when there is uptake
            CALL omsti(LSno)
            CALL omsti(i)
            CALL omstr(sumfrc)
            sgrp = 5
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
      END DO

   END IF

   !     get other parameters required to handle first-order reactions
   i2a = 135
   i2b = 136
   i4a = 5
   i4b = 4
   CALL firstp(OUtlev, UUnits, DElt60, i2a, i1, i4a, i2b, i0, i4b, CNump, BNump, LSno, MEssu, &
         & MSgfl, PWcnt(6), GPpm(1), SPpm(1), UPpm(1), LPpm(1), APpm(1))

   IF (FOrpfg/=0) THEN
      !       get parameters to simulate phosphate ads/des using
      !       single-valued freundlich equation
      i2a = 137
      i2b = 138
      CALL svalp(OUtlev, MEssu, UUnits, i2a, i1, i2b, i0, GPpm(6), SPpm(5), UPpm(5), LPpm(5), &
            & APpm(5))
   END IF

   !     state variables
   !     counters for indicating when reaction rates are to be recalculated
   BIvlp = BNump
   CIvlp = CNump

   !     initial storages
   i2a = 142
   i2b = 143
   i4a = 4
   i4b = 1
   CALL storge(MEssu, OUtlev, UUnits, i2a, i4a, headg, i2b, i4b, i0, i00, SP, UP, ipx, LP, AP, TP, &
         & TOtpho)
   IP = ipx(1)
   TPho(1) = SP(1) + SP(2) + SP(3) + SP(4)
   TPho(2) = UP(1) + UP(2) + UP(3) + UP(4)
   TPho(3) = IP
   TPho(4) = LP(1) + LP(2) + LP(3) + LP(4)
   TPho(5) = AP(1) + AP(2) + AP(3) + AP(4)

   IF (OUtlev > 1) THEN
      !       end processing section message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION PHOS")
   END IF

END SUBROUTINE pphos


SUBROUTINE phos
   USE hspf_scratch_cplph, ONLY: &
         agws, &
         akplp, &
         akplpm, &
         alsm, &
         ap, &
         apdfc, &
         appm, &
         apputg, &
         aprxf, &
         apuptg, &
         apuptm, &
         bivlp, &
         bnump, &
         civlp, &
         cnump, &
         crpdat, &
         crpday, &
         crpfrc, &
         datim, &
         day, &
         dayfg, &
         delt60, &
         forpfg, &
         frac, &
         fracfp, &
         gppm, &
         ip, &
         itmaxp, &
         ivl1, &
         lgtfp, &
         lgtmp, &
         lip4s, &
         lip4sx, &
         lisdpx, &
         lisedp, &
         lkplp, &
         lkplpm, &
         llsm, &
         lp, &
         lpdfc, &
         lppm, &
         lpputg, &
         lprxf, &
         lpuptg, &
         lpuptm, &
         lsno, &
         lzs, &
         messu, &
         mon, &
         msgfl, &
         mst, &
         mstfp, &
         mstlfg, &
         ncrp, &
         nday, &
         ndays, &
         nitrfg, &
         nxtmon, &
         orpmn, &
         p4imb, &
         pecnt, &
         pestfg, &
         phacfp, &
         phacnm, &
         phaddr, &
         phadep, &
         phadfg, &
         phadwt, &
         phaffp, &
         phafxm, &
         phoif, &
         pmxrat, &
         pophos, &
         prec, &
         precfp, &
         pstfg, &
         pswcnt, &
         puptfg, &
         puptfm, &
         puptgt, &
         pwcnt, &
         sedfg, &
         sedp, &
         skplp, &
         skplpm, &
         slme, &
         slsm, &
         sltfp, &
         sltmp, &
         sosdfp, &
         sosed, &
         sosedp, &
         sp, &
         spdfc, &
         sppm, &
         spputg, &
         sprxf, &
         spuptg, &
         spuptm, &
         ssp4s, &
         stfg, &
         surs, &
         totpho, &
         tp, &
         tpdfc, &
         tpho, &
         tsp4s, &
         ukplp, &
         ukplpm, &
         ulsm, &
         ultfp, &
         ultmp, &
         up, &
         updfc, &
         uppm, &
         upputg, &
         uprxf, &
         upuptg, &
         upuptm, &
         uzs, &
         vputfg, &
         wiltpt, &
         yr
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate phosphorus behavior in detail

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHOS2 + + +

   !  + + + SAVES + + +
   CHARACTER(4), DIMENSION(4), SAVE :: layid
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brxpfg, crxpfg, flgval, i, j, n, reqfg, tmpfg
   REAL :: fsd, moistm, phadcn, phadfx
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA layid/"SURF", "UPPR", "LOWR", "GRND"/
   DATA tssub/1, 1/
   DATA optyp, secnam/"PERLND", "PHOS  "/

   !  + + + EXTERNALS + + +
   EXTERNAL agrget, hreqts, phorxn, sdfrac, sedmov, submov, topmov, yupini, yuptgt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tmpfg = 0
   !     check whether soil temperature is required
   IF (FOrpfg == 0) tmpfg = 1
   !       get time series needed for agrichemical sections
   !       the time series for the agri-chemical sections
   !       are already available
   IF ((PEstfg == 0 .AND. NItrfg == 0) .OR. tmpfg/=0) CALL agrget(MEssu, MSgfl, DAtim, LSno, SEdfg,&
         & MStlfg, PStfg, tmpfg, IVl1, SOsdfp, MStfp, FRacfp, SLtfp, ULtfp, LGtfp, secnam, SOsed, &
         & MSt, FRac, SLtmp, ULtmp, LGtmp)
   !THJ      PREC= PAD(PRECFP+IVL1)
   reqfg = 2
   tsnam = "PREC  "
   CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, PRec)

   !     get lateral inflows
   DO i = 1, 5
      IF (LIp4sx(i) >= 1) THEN
         !         lateral inflow of solution phosphate
         LIp4s(i) = PAd(LIp4sx(i) + IVl1)
      ELSE
         LIp4s(i) = 0.0
      END IF
   END DO

   DO i = 1, 2
      IF (LIsdpx(i) >= 1) THEN
         !         lateral inflow of sediment-associated p
         LIsedp(i) = PAd(LIsdpx(i) + IVl1)
      ELSE
         !         no lateral inflow
         LIsedp(i) = 0.0
      END IF
   END DO

   !     compute atmospheric deposition influx
   DO j = 1, 2
      DO i = 1, 2
         n = 4 * (j - 1) + 2 * (i - 1) + 1
         !         dry deposition
         IF (PHadfg(n) <= -1) THEN
            !THJ            PHADDR(J,I)= PAD(PHAFFP(J,I)+IVL1)
            reqfg = 4
            opfgnm = "PHADFG"
            tsnam = "PHADFX"
            tssub(1) = j
            tssub(2) = i
            CALL hreqts(PHaffp(j, i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, PHadfg(n), phadfx)
            PHaddr(j, i) = phadfx
         ELSE IF (PHadfg(n) >= 1) THEN
            PHaddr(j, i) = dayval(PHafxm(MOn, j, i), PHafxm(NXtmon, j, i), DAy, NDays)
         ELSE
            PHaddr(j, i) = 0.0
         END IF
         !         wet deposition
         IF (PHadfg(n + 1) <= -1) THEN
            !THJ            PHADWT(J,I)= PREC*PAD(PHACFP(J,I)+IVL1)
            reqfg = 4
            opfgnm = "PHADFG"
            tsnam = "PHADCN"
            tssub(1) = j
            tssub(2) = i
            CALL hreqts(PHacfp(j, i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, PHadfg(n + 1), phadcn)
            PHadwt(j, i) = PRec * phadcn
         ELSE IF (PHadfg(n + 1) >= 1) THEN
            PHadwt(j, i) = PRec * dayval(PHacnm(MOn, j, i), PHacnm(NXtmon, j, i), DAy, NDays)
         ELSE
            PHadwt(j, i) = 0.0
         END IF
         PHadep(j, i) = PHaddr(j, i) + PHadwt(j, i)
      END DO
   END DO
   tssub(1) = 1
   tssub(2) = 1

   !     re-sum application accumulators in case a special action
   !     occurred this interval
   DO j = 1, 5
      PHoif(3, j) = PHoif(1, j) + PHoif(2, j)
   END DO

   !     determine when reactions should be done

   IF (BIvlp == BNump) THEN
      !       biochemical reaction fluxes are to be recalculated this
      !       interval
      !       set biochemical reaction flag on
      brxpfg = 1
      BIvlp = 1
   ELSE
      !       biochemical reaction fluxes are not to be recalculated
      !       this interval
      BIvlp = BIvlp + 1
      brxpfg = 0
   END IF

   IF (CIvlp == CNump) THEN
      !       chemical reaction (adsorption/desorption) fluxes are
      !       to be calculated this interval
      !       set chemical (adsorption/desorption) reaction flag on
      crxpfg = 1
      CIvlp = 1
   ELSE
      !       chemical reaction (adsorption/desorption) fluxes are not
      !       to be recalculated this interval
      CIvlp = CIvlp + 1
      crxpfg = 0
   END IF

   IF (DAyfg == 1) THEN
      !       it is the first interval of the day
      IF ((PUptfg == 0) .AND. (VPutfg == 1)) THEN
         !         first order plant uptake reaction rate parmameters for
         !         phosphorus are allowed to vary throughout the year
         !         interpolate for the daily value

         !         linearly interpolate skplp between two values from the
         !         monthly array skplpm(12)
         SKplp = dayval(SKplpm(MOn), SKplpm(NXtmon), DAy, NDays)

         !         linearly interpolate ukplp between two values from the
         !         monthly array ukplpm(12)
         UKplp = dayval(UKplpm(MOn), UKplpm(NXtmon), DAy, NDays)

         !         linearly interpolate lkplp between two values from the
         !         monthly array lkplpm(12)
         LKplp = dayval(LKplpm(MOn), LKplpm(NXtmon), DAy, NDays)

         !         linearly interpolate akplp between two values from the
         !         monthly array akplpm(12)
         AKplp = dayval(AKplpm(MOn), AKplpm(NXtmon), DAy, NDays)
         !         plant uptake reaction rate parameters for phosphorus do not
         !         vary throughout the year.  values for skplp, ukplp, lkplp,
         !         and akplp have been supplied by the run interpreter
      END IF

      IF (PUptfg == 1) THEN
         !         yield-based plant uptake parameters vary monthly, and
         !         daily targets must be calculated from a trapezoidal
         !         function

         !           get initial values of previous month's final daily uptake target
         IF (STfg == 1) CALL yupini(DElt60, YR, MOn, DAy, NDay, NCrp, CRpdat, CRpday, CRpfrc, &
               & PUptgt, PUptfm, SPuptm, UPuptm, LPuptm, APuptm, SPputg, &
               & UPputg, LPputg, APputg)
         CALL yuptgt(DElt60, YR, MOn, DAy, NDays, NCrp, CRpdat, CRpday, CRpfrc, PUptgt, PUptfm, &
               & SPuptm, UPuptm, LPuptm, APuptm, SPputg, UPputg, LPputg, APputg, SPdfc, UPdfc, &
               & LPdfc, APdfc, TPdfc, SPuptg, UPuptg, LPuptg, APuptg)

      END IF
   END IF

   !     update storages for atmospheric deposition
   SP(1) = SP(1) + LIsedp(1) + PHadep(2, 1)
   SP(2) = SP(2) + LIsedp(2)
   SP(3) = SP(3) + LIp4s(1) + PHadep(1, 1)
   UP(1) = UP(1) + PHadep(2, 2)
   UP(3) = UP(3) + LIp4s(2) + PHadep(1, 2)
   IP = IP + LIp4s(3)

   IF (SOsed > 0.0) THEN
      !       there is sediment/soil being eroded from the land surface

      !       determine the fraction of phosphorus in the
      !       surface layer storage being removed on/with sediment
      CALL sdfrac(SOsed, SLme, LSno, DAtim, MEssu, MSgfl, PSwcnt(1), PSwcnt(2), fsd)

      !       transport organic phosphorus with/on sediment
      CALL sedmov(fsd, SP(1), SEdp(1))

      !       transport adsorbed phosphate with/on sediment
      CALL sedmov(fsd, SP(2), SEdp(2))
   ELSE
      !       there is no sediment/soil being eroded from the land
      !       surface so zero fluxes
      SEdp(1) = 0.0
      SEdp(2) = 0.0
   END IF

   !     move solution phosphate with water in the topsoil layers
   CALL topmov(FRac, SP(3), UP(3), IP, TSp4s)

   !     perform reactions on phosphorus in the surface layer storage
   CALL phorxn(LSno, MSgfl, DAtim, MEssu, ITmaxp, GPpm, brxpfg, crxpfg, FOrpfg, SLtmp, MSt(1), &
         & SLsm, SPpm, layid(1), SKplp, PUptfg, SPuptg, PMxrat, WIltpt(1), SUrs, SPdfc, PWcnt, &
         & PEcnt, SP, SPrxf)

   !     perform reactions on phosphorus in the upper layer
   !     principal storage
   CALL phorxn(LSno, MSgfl, DAtim, MEssu, ITmaxp, GPpm, brxpfg, crxpfg, FOrpfg, ULtmp, MSt(2), &
         & ULsm, UPpm, layid(2), UKplp, PUptfg, UPuptg, PMxrat, WIltpt(2), UZs, UPdfc, PWcnt, &
         & PEcnt, UP, UPrxf)

   !     add lateral inflows
   LP(3) = LP(3) + LIp4s(4)
   AP(3) = AP(3) + LIp4s(5)

   !     transport solution phosphate in the subsurface layers
   CALL submov(TSp4s(3), FRac(6), FRac(7), FRac(8), LP(3), AP(3), SSp4s)

   !     perform reactions on phosphorus in the lower layer storage
   CALL phorxn(LSno, MSgfl, DAtim, MEssu, ITmaxp, GPpm, brxpfg, crxpfg, FOrpfg, LGtmp, MSt(4), &
         & LLsm, LPpm, layid(3), LKplp, PUptfg, LPuptg, PMxrat, WIltpt(3), LZs, LPdfc, PWcnt, &
         & PEcnt, LP, LPrxf)

   !     perform reactions on phosphorus in the active
   !     groundwater storage
   !     the calculation of mst(5) in section mstlay results in a
   !     non-zero value when frac(8)=1.0.  this causes adsorption
   !     calculations by sv to compute a negative po4 storage;
   !     moistm is a dummy soil moisture which is set to 0.0 if
   !     frac(8)= 1.0.
   moistm = MSt(5)
   IF (FRac(8) >= 1.0) moistm = 0.0

   CALL phorxn(LSno, MSgfl, DAtim, MEssu, ITmaxp, GPpm, brxpfg, crxpfg, FOrpfg, LGtmp, moistm, &
         & ALsm, APpm, layid(4), AKplp, PUptfg, APuptg, PMxrat, WIltpt(4), AGws, APdfc, PWcnt, &
         & PEcnt, AP, APrxf)

   !     find total phosphorus outflows due to overland flow erosion
   SOsedp = SEdp(1) + SEdp(2)

   !     find total outflow of phosphorus from the pervious land segment
   POphos = TSp4s(1) + TSp4s(5) + SSp4s(3) + SOsedp

   !     store fluxes for po4 immobilization, orgp mineralization
   P4imb(1) = SPrxf(4)
   ORpmn(1) = SPrxf(3)
   P4imb(2) = UPrxf(4)
   ORpmn(2) = UPrxf(3)
   P4imb(3) = LPrxf(4)
   ORpmn(3) = LPrxf(3)
   P4imb(4) = APrxf(4)
   ORpmn(4) = APrxf(3)
   P4imb(5) = P4imb(1) + P4imb(2) + P4imb(3) + P4imb(4)
   ORpmn(5) = ORpmn(1) + ORpmn(2) + ORpmn(3) + ORpmn(4)

   !     find the totals of phosphorus in soil storage
   TP(1) = SP(1) + UP(1) + LP(1) + AP(1)
   TP(2) = SP(2) + UP(2) + LP(2) + AP(2)
   TP(3) = SP(3) + IP + UP(3) + LP(3) + AP(3)

   !     find the total phosphorus in plant storage
   TP(4) = SP(4) + UP(4) + LP(4) + AP(4)

   !       find the total P uptake deficit
   IF (PUptfg == 1) TPdfc = SPdfc + UPdfc + LPdfc + APdfc

   !     total phosphorus in storage
   TPho(1) = SP(1) + SP(2) + SP(3) + SP(4)
   TPho(2) = UP(1) + UP(2) + UP(3) + UP(4)
   TPho(3) = IP
   TPho(4) = LP(1) + LP(2) + LP(3) + LP(4)
   TPho(5) = AP(1) + AP(2) + AP(3) + AP(4)
   TOtpho = TP(1) + TP(2) + TP(3) + TP(4)

END SUBROUTINE phos


SUBROUTINE phoacc(Frmrow, Torow)
   USE hspf_scratch_cplph, ONLY: &
         pcfx1, &
         pcfx2, &
         pcfx3, &
         pcfx4, &
         pcfx5, &
         pcfx6, &
         pcfx7, &
         phoif, &
         pholif, &
         psdif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section phos

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHOS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i2, i3, i5, j
   REAL :: r0

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec, setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i3 = 3
   i5 = 5
   r0 = 0.0

   !thj  add next line to fix bug
   PHoif(3, Frmrow) = PHoif(1, Frmrow) + PHoif(2, Frmrow)
   CALL accvec(i3, PHoif(1, Frmrow), PHoif(1, Torow))
   !       reset current value of special-action accumulators
   IF (Torow == 3) CALL setvec(i3, r0, PHoif(1, 1))

   CALL accvec(i5, PHolif(1, Frmrow), PHolif(1, Torow))

   CALL accvec(i2, PSdif(1, Frmrow), PSdif(1, Torow))

   CALL accvec(i2, PCfx1(1, Frmrow), PCfx1(1, Torow))

   CALL accvec(i5, PCfx2(1, Frmrow), PCfx2(1, Torow))

   CALL accvec(i3, PCfx3(1, Frmrow), PCfx3(1, Torow))

   CALL accvec(i5, PCfx4(1, Frmrow), PCfx4(1, Torow))

   CALL accvec(i5, PCfx5(1, Frmrow), PCfx5(1, Torow))

   DO j = 1, 2
      DO i = 1, 2
         PCfx6(j, i, Torow) = PCfx6(j, i, Torow) + PCfx6(j, i, Frmrow)
         PCfx7(j, i, Torow) = PCfx7(j, i, Torow) + PCfx7(j, i, Frmrow)
      END DO
   END DO

END SUBROUTINE phoacc


SUBROUTINE phoprt(Lev, Printu, Agmaid, Mfacta, Mfactb, Unitfg, Binu)
   USE hspf_scratch_cplph, ONLY: &
         ap, &
         bflag, &
         datim, &
         ip, &
         lip4sx, &
         lisdpx, &
         lp, &
         lsno, &
         messu, &
         msgfl, &
         pcfx1, &
         pcfx2, &
         pcfx3, &
         pcfx4, &
         pcfx5, &
         pcfx6, &
         pcfx7, &
         pdfct, &
         pflag, &
         phadfg, &
         phoif, &
         pholif, &
         psdif, &
         puptfg, &
         pwcnt, &
         sp, &
         totp, &
         tp, &
         up
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quanities from internal to external units, and
   !     produce printout

   !  + + + DUMMY ARGUMENTS + + +
   !     BINU   - fortran unit number on which to write binary output

   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   CHARACTER(8), INTENT(IN) :: Agmaid
   REAL, INTENT(IN) :: Mfacta
   REAL, INTENT(IN) :: Mfactb
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     AGMAID - ???
   !     MFACTA - ???
   !     MFACTB - ???
   !     UNITFG - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHOS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, adfg, i, i0, i1, i2, i3, i4, i5, j, latfg, n
   REAL, DIMENSION(75) :: aprint
   CHARACTER(48), DIMENSION(2, 2) :: cadtot, ccflx6, ccflx7
   CHARACTER(48), DIMENSION(2) :: ccflx1, clifx2
   CHARACTER(48), DIMENSION(5) :: ccflx2, ccflx4, ccflx5, cdefct, clifx1
   CHARACTER(48), DIMENSION(3) :: ccflx3, ciflx
   CHARACTER(256), DIMENSION(75) :: chead
   INTEGER, DIMENSION(75) :: clen
   CHARACTER(48), DIMENSION(4) :: cstat
   INTEGER, DIMENSION(5) :: exdat
   REAL :: matdif, matin, padall, plip4s, plipho, plipsd, ppopho, ppopo4, psosd, pstati, pstor, &
         & pstors, total
   REAL, DIMENSION(2, 2) :: padtot, pcflx6, pcflx7
   REAL, DIMENSION(2) :: pcflx1, plifx2
   REAL, DIMENSION(5) :: pcflx2, pcflx4, pcflx5, pdefct, plifx1
   REAL, DIMENSION(3) :: pcflx3, piflx
   REAL, DIMENSION(4) :: pstat
   CHARACTER(48) :: unitid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL balchk, binhed, binrec, exdate, trnvec

   !     + + + HISTORY + + +
   !     03/27/2007  jlk fixed applications so that data is always
   !                 written if header has been written

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i5 = 5

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat(1) = "ORGANIC P"
   cstat(2) = "PO4-P ADS"
   cstat(3) = "PO4-P SOL"
   cstat(4) = "PLANT P"
   cdefct(1) = "SPDFC"
   cdefct(2) = "UPDFC"
   cdefct(3) = "LPDFC"
   cdefct(4) = "APDFC"
   cdefct(5) = "TPDFC"
   ccflx6(1, 1) = "PO4-P - SURFACELAYER - DRY"
   ccflx6(1, 2) = "PO4-P - UPPER LAYER - DRY"
   ccflx6(2, 1) = "ORG-P - SURFACELAYER - DRY"
   ccflx6(2, 2) = "ORG-P - UPPER LAYER - DRY"
   ccflx7(1, 1) = "PO4-P - SURFACELAYER - WET"
   ccflx7(1, 2) = "PO4-P - UPPER LAYER - WET"
   ccflx7(2, 1) = "ORG-P - SURFACELAYER - WET"
   ccflx7(2, 2) = "ORG-P - UPPER LAYER - WET"
   cadtot(1, 1) = "PO4-P - SURFACELAYER - TOTAL"
   cadtot(1, 2) = "PO4-P - UPPER LAYER - TOTAL"
   cadtot(2, 1) = "ORG-P - SURFACELAYER -TOTAL"
   cadtot(2, 2) = "ORG-P - UPPER LAYER - TOTAL"
   ciflx(1) = "IPO4"
   ciflx(2) = "IORP"
   ciflx(3) = "PHOSPHORUS - ALL FORMS"
   clifx1(1) = "SLIP4S"
   clifx1(2) = "ULIP4S"
   clifx1(3) = "ILIP4S"
   clifx1(4) = "LLIP4S"
   clifx1(5) = "ALIP4S"
   clifx2(1) = "SDIORP"
   clifx2(2) = "SDIP4A"
   ccflx2(1) = "PO4-P IN SOLUTION - SURFACE LAYER - OUTFLOW"
   ccflx2(2) = "PO4-P IN SOLUTION - SURFACE LAYER - PERC"
   ccflx2(3) = "PO4-P IN SOLUTION - UPPER LAYER - PERC"
   ccflx2(4) = "PO4-P IN SOLUTION - UPPER LAYER - TO TRANS"
   ccflx2(5) = "PO4-P IN SOLUTION - INTERFLOW - OUTFLOW"
   ccflx3(1) = "PO4-P IN SOLUTION - LOWER LAYER - PERC"
   ccflx3(2) = "PO4-P IN SOLUTION - LOWER LAYER - DEEP PERC"
   ccflx3(3) = "PO4-P IN SOLUTION - GROUNDWATER - OUTFLOW"
   ccflx1(1) = "SDORP"
   ccflx1(2) = "SDP4A"
   ccflx4(1) = "SP4IMB"
   ccflx4(2) = "UP4IMB"
   ccflx4(3) = "LP4IMB"
   ccflx4(4) = "AP4IMB"
   ccflx4(5) = "TP4IMB"
   ccflx5(1) = "SORPMN"
   ccflx5(2) = "UORPMN"
   ccflx5(3) = "LORPMN"
   ccflx5(4) = "AORPMN"
   ccflx5(5) = "TORPMN"

   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** PHOS ***")

      !       print headings on unit printu
      WRITE(Printu, 99002) Agmaid
      99002 FORMAT(/, "   STATE VARIABLES   ", a8, 69X, "LAYER DERIVED")
      WRITE(Printu, 99003)
      99003 FORMAT(/, "     STORAGES BY LAYERS", 9X, "ORGANIC P", 11X, "PO4-P ADS PO4-P SOL", 33X, &
            &"PLANT P", 14X, "TOTALS")
   END IF

   CALL trnvec(i4, SP, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4)
   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99004) pstat, total
      99004 FORMAT(/, " ", 6X, "SURFACE LAYER", 11X, f10.3, 10X, 2F10.3, 30X, f10.3, 10X, f10.3)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      !       compile values for binary printout
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pstat(i)
         chead(acnt) = trim(cstat(i)) // " - SURFACE LAYER"
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL - SURFACE LAYER"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   CALL trnvec(i4, UP, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4)
   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99005) pstat, total
      99005 FORMAT(" ", 6X, "UPPER PRINCIPAL", 9X, f10.3, 10X, 2F10.3, 30X, f10.3, 10X, f10.3)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      !       compile values for binary printout
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pstat(i)
         chead(acnt) = trim(cstat(i)) // " - UPPER PRINCIPAL"
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL - UPPER PRINCIPAL"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   pstati = IP * Mfacta + Mfactb
   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99006) pstati, pstati
      99006 FORMAT(" ", 6X, "UPPER TRANSITORY(INTER) ", 30X, f10.3, 50X, f10.3)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      !       compile values for binary printout
      acnt = acnt + 1
      aprint(acnt) = pstati
      chead(acnt) = trim(cstat(3)) // " - UPPER TRANSITORY"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstati
      chead(acnt) = "TOTAL - UPPER TRANSITORY"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   CALL trnvec(i4, LP, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4)
   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99007) pstat, total
      99007 FORMAT(" ", 6X, "LOWER LAYER", 13X, f10.3, 10X, 2F10.3, 30X, f10.3, 10X, f10.3)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      !       compile values for binary printout
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pstat(i)
         chead(acnt) = trim(cstat(i)) // " - LOWER LAYER"
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL - LOWER LAYER"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   CALL trnvec(i4, AP, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4)
   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99008) pstat, total
      99008 FORMAT(" ", 6X, "ACTIVE GROUNDWATER", 6X, f10.3, 10X, 2F10.3, 30X, f10.3, 10X, f10.3)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      !       compile values for binary printout
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pstat(i)
         chead(acnt) = trim(cstat(i)) // " - ACTIVE GROUNDWATER"
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL - ACTIVE GROUNDWATER"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   CALL trnvec(i4, TP, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4)
   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99009) pstat, total
      99009 FORMAT(/, " ", 6X, "TOTALS", 18X, f10.3, 10X, 2F10.3, 30X, f10.3, 10X, f10.3)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      !       compile values for binary printout
      DO i = 1, 4
         acnt = acnt + 1
         aprint(acnt) = pstat(i)
         chead(acnt) = trim(cstat(i)) // " - TOTALS"
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL - TOTALS"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   IF (PUptfg == 1) THEN
      !       print out deficits from yield-based plant uptake algorithm
      IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
         WRITE(Printu, 99010)
         99010 FORMAT(/, 5X, "  UPTAKE DEFICITS BY LAYER", 13X, "SURFACE", 10X, "UPPER PRIN", 15X, &
               &"LOWER", 11X, "ACTIVE GW", 15X, "TOTAL")
         WRITE(Printu, 99011)
         99011 FORMAT(45X, " SPDFC", 14X, " UPDFC", 14X, " LPDFC", 14X, " APDFC", 14X, " TPDFC")
      END IF
      CALL trnvec(i5, PDfct, Mfacta, Mfactb, pdefct)
      IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
         WRITE(Printu, 99012) pdefct
         99012 FORMAT(31X, 5(10X, (1PE10.3)))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = pdefct(i)
            chead(acnt) = cdefct(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99013) Agmaid
      99013 FORMAT(/, "   FLUXES", 12X, a8)
   END IF

   latfg = 0
   adfg = 0
   DO n = 1, 5
      IF (LIp4sx(n) >= 1) latfg = 1
   END DO
   DO n = 1, 2
      IF (LIsdpx(n) >= 1) latfg = 1
   END DO

   DO j = 1, 2
      DO i = 1, 2
         n = 4 * (j - 1) + 2 * (i - 1) + 1
         IF ((PHadfg(n)/=0) .OR. (PHadfg(n + 1)/=0)) adfg = 1
      END DO
   END DO

   padall = 0.0
   IF (adfg == 1) THEN
      DO j = 1, 2
         DO i = 1, 2
            n = 4 * (j - 1) + 2 * (i - 1) + 1
            IF ((PHadfg(n)/=0) .OR. (PHadfg(n + 1)/=0)) THEN
               IF (PHadfg(n)/=0) THEN
                  pcflx6(i, j) = PCfx6(i, j, Lev) * Mfacta
               ELSE
                  pcflx6(i, j) = 0.0
               END IF
               IF (PHadfg(n + 1)/=0) THEN
                  pcflx7(i, j) = PCfx7(i, j, Lev) * Mfacta
               ELSE
                  pcflx7(i, j) = 0.0
               END IF
               padtot(i, j) = pcflx6(i, j) + pcflx7(i, j)
               padall = padall + padtot(i, j)
            END IF
         END DO
      END DO

      IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
         WRITE(Printu, 99014)
         99014 FORMAT(/, "     ATMOSPHERIC DEPOSITION    <-------SURFACE", &
               &" LAYER--------><------UPPER LAYER PRIN------>")
         WRITE(Printu, 99015)
         99015 FORMAT(31X, "       DRY       WET     TOTAL       DRY", "       WET     TOTAL")
         WRITE(Printu, 99016) pcflx6(1, 1), pcflx7(1, 1), padtot(1, 1), pcflx6(1, 2), &
               & pcflx7(1, 2), padtot(1, 2)
         99016 FORMAT(7X, "PO4-P", 19X, 6(1PE10.3))
         WRITE(Printu, 99017) pcflx6(2, 1), pcflx7(2, 1), padtot(2, 1), pcflx6(2, 2), &
               & pcflx7(2, 2), padtot(2, 2)
         99017 FORMAT(7X, "ORG-P", 19X, 6(1PE10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
         DO i = 1, 2
            DO j = 1, 2
               acnt = acnt + 1
               aprint(acnt) = pcflx6(i, j)
               chead(acnt) = ccflx6(i, j)
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = pcflx7(i, j)
               chead(acnt) = ccflx7(i, j)
               clen(acnt) = len_trim(chead(acnt))
               acnt = acnt + 1
               aprint(acnt) = padtot(i, j)
               chead(acnt) = cadtot(i, j)
               clen(acnt) = len_trim(chead(acnt))
            END DO
         END DO
      END IF

   END IF

   CALL trnvec(i3, PHoif(1, Lev), Mfacta, Mfactb, piflx)
   IF (piflx(3) > 0.0) THEN
      !       print application amount
      IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
         WRITE(Printu, 99018)
         99018 FORMAT(/, 5X, "APPLICATIONS", 14X, " PHOSPHATE ORGANIC P", " PHOSPHORUS")
         WRITE(Printu, 99019)
         99019 FORMAT(31X, "      IPO4      IORP ALL FORMS")
         WRITE(Printu, 99020) piflx
         99020 FORMAT(31X, 3F10.3)
      END IF
   END IF
   !     need to always write out binary form data (if requested)
   !     to match headers
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      DO i = 1, 3
         acnt = acnt + 1
         aprint(acnt) = piflx(i)
         chead(acnt) = ciflx(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   plipho = 0.0
   IF (latfg == 1) THEN
      !       lateral inflows to print
      plip4s = 0.0
      plipsd = 0.0
      DO n = 1, 5
         plifx1(n) = PHolif(n, Lev) * Mfacta
         plip4s = plip4s + plifx1(n)
         plipho = plipho + plifx1(n)
      END DO
      DO n = 1, 2
         plifx2(n) = PSdif(n, Lev) * Mfacta
         plipsd = plipsd + plifx2(n)
         plipho = plipho + plifx2(n)
      END DO

      IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
         WRITE(Printu, 99021)
         99021 FORMAT("     LATERAL INFLOWS           <------------", &
               &"-------------SOLUTION------------------------->", &
               &"<---------ON SEDIMENT-------->     TOTAL")
         WRITE(Printu, 99022)
         99022 FORMAT(31X, "   SURFACE     UPPER INTERFLOW     LOWER", &
               &" ACTIVE GW     TOTAL      ORGP     PO4-P     TOTAL")
         WRITE(Printu, 99023)
         99023 FORMAT(31X, "    SLIP4S    ULIP4S    ILIP4S    LLIP4S", &
               &"    ALIP4S    TLIP4S    SDIORP    SDIP4A    SDIPHO", "    TLIPHO")
         WRITE(Printu, 99024) plifx1, plip4s, plifx2, plipsd, plipho
         99024 FORMAT(31X, 1PE10.3, 9E10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = plifx1(i)
            chead(acnt) = clifx1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = plip4s
         chead(acnt) = "TLIP4S"
         clen(acnt) = 6
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = plifx2(i)
            chead(acnt) = clifx2(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = plipsd
         chead(acnt) = "SDIPHO"
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = plipho
         chead(acnt) = "TLIPHO"
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END IF

   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99025)
      99025 FORMAT(/, "     FLOWS OF P IN SOLUTION    <--SURFACE LAYER--->", &
            &"<-UPPER LAYER PRIN-> INTERFLOW", 10X, "<---LOWER LAYER---->", 9X, "GROUNDWATER")
      WRITE(Printu, 99026)
      99026 FORMAT(" ", 30X, "   OUTFLOW      PERC      PERC  TO TRANS   ", "OUTFLOW", 16X, &
            &"PERC DEEP PERC", 13X, "OUTFLOW")
   END IF
   CALL trnvec(i5, PCfx2(1, Lev), Mfacta, Mfactb, pcflx2)

   CALL trnvec(i3, PCfx3(1, Lev), Mfacta, Mfactb, pcflx3)

   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99027) pcflx2, pcflx3
      99027 FORMAT(" ", 6X, "PO4-P IN SOLUTION", 7X, 5(1PE10.3), 10X, 2(1PE10.3), 10X, (1PE10.3))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx2(i)
         chead(acnt) = ccflx2(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      DO i = 1, 3
         acnt = acnt + 1
         aprint(acnt) = pcflx3(i)
         chead(acnt) = ccflx3(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99028)
      99028 FORMAT(/, "     OTHER OUTFLOWS", 14X, "SEDIMENT ASSOCIATED OUTFLOWS", 10X, &
            &"<--TOTAL OUTFLOW--->")
      WRITE(Printu, 99029)
      99029 FORMAT(" ", 30X, " ORGANIC P PO4-P ADS     TOTAL", 15X, "PO4-P  PHOSPHOR")
      WRITE(Printu, 99030)
      99030 FORMAT(" ", 35X, "SDORP     SDP4A    SOSEDP", 15X, "POPO4    POPHOS")
   END IF

   CALL trnvec(i2, PCfx1(1, Lev), Mfacta, Mfactb, pcflx1)

   psosd = pcflx1(1) + pcflx1(2)
   ppopo4 = pcflx1(2) + pcflx2(1) + pcflx2(5) + pcflx3(3)
   ppopho = ppopo4 + pcflx1(1)

   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99031) pcflx1, psosd, ppopo4, ppopho
      99031 FORMAT(" ", 30X, 3(1PE10.3), 10X, 2(1PE10.3))
      WRITE(Printu, 99032)
      99032 FORMAT(/, "  PO4 IMMOBILIZATION BY LAYER", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
            "LOWER", &
            & 11X, "ACTIVE GW", 15X, "TOTAL")
      WRITE(Printu, 99033)
      99033 FORMAT(" ", 44X, "SP4IMB", 14X, "UP4IMB", 14X, "LP4IMB", 14X, "AP4IMB", 14X, &
            "TP4IMB")
   END IF
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      DO i = 1, 2
         acnt = acnt + 1
         aprint(acnt) = pcflx1(i)
         chead(acnt) = ccflx1(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = psosd
      chead(acnt) = "SOSEDP"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = ppopo4
      chead(acnt) = "POPO4"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = ppopho
      chead(acnt) = "POPHOS"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   CALL trnvec(i5, PCfx4(1, Lev), Mfacta, Mfactb, pcflx4)

   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99034) pcflx4
      WRITE(Printu, 99035)
      99035 FORMAT(/, " ", "ORGP MINERALIZATION BY LAYER", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
            &"LOWER", 11X, "ACTIVE GW", 15X, "TOTAL")
      WRITE(Printu, 99036)
      99036 FORMAT(" ", 44X, "SORPMN", 14X, "UORPMN", 14X, "LORPMN", 14X, "AORPMN", 14X, &
            "TORPMN")
   END IF
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx4(i)
         chead(acnt) = ccflx4(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   CALL trnvec(i5, PCfx5(1, Lev), Mfacta, Mfactb, pcflx5)

   IF (Printu > 0 .AND. PFlag(11) <= Lev) WRITE(Printu, 99034) pcflx5
   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx5(i)
         chead(acnt) = ccflx5(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     phosphorus balance check and report
   IF (Unitfg == 1) THEN
      !       english
      unitid = "   LB/AC"
   ELSE
      !       metric
      unitid = "   KG/HA"
   END IF

   !     convert storages to external units for balance
   pstors = TOtp(Lev) * Mfacta + Mfactb
   pstor = TOtp(1) * Mfacta + Mfactb

   !     find the net output of phosphorus from the pls
   !     application plus deposition minus outflow minus deep gw loss
   matin = padall + piflx(3) + plipho
   matdif = matin - (ppopho + pcflx3(2))

   CALL balchk(i1, LSno, DAtim, MEssu, Printu, MSgfl, pstors, pstor, matin, matdif, unitid, i1, &
         & PWcnt(1))

   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(11) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'PERLND  ',LSNO,'PHOS    ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "PERLND  ", LSno, "PHOS    ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(11) = -BFlag(11)
      END IF
      !       WRITE (BINU) I1,'PERLND  ', LSNO,'PHOS    ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "PERLND  ", LSno, "PHOS    ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99034 FORMAT(" ", 30X, 5(10X, (1PE10.3)))

END SUBROUTINE phoprt


SUBROUTINE phorst(Lev)
   USE hspf_scratch_cplph, ONLY: &
         pcfx1, &
         pcfx2, &
         pcfx3, &
         pcfx4, &
         pcfx5, &
         pcfx6, &
         pcfx7, &
         phoif, &
         pholif, &
         psdif, &
         totp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables
   !     used in material balance check for section phos

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHOS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i2, i3, i5, j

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

   CALL setvec(i3, 0.0, PHoif(1, Lev))

   CALL setvec(i5, 0.0, PHolif(1, Lev))

   CALL setvec(i2, 0.0, PSdif(1, Lev))

   CALL setvec(i2, 0.0, PCfx1(1, Lev))

   CALL setvec(i5, 0.0, PCfx2(1, Lev))

   CALL setvec(i3, 0.0, PCfx3(1, Lev))

   CALL setvec(i5, 0.0, PCfx4(1, Lev))

   CALL setvec(i5, 0.0, PCfx5(1, Lev))

   DO j = 1, 2
      DO i = 1, 2
         PCfx6(j, i, Lev) = 0.0
         PCfx7(j, i, Lev) = 0.0
      END DO
   END DO

   !     keep storage in state variable used for
   !     material balance check

   TOtp(Lev) = TOtp(1)

END SUBROUTINE phorst


SUBROUTINE phorxn(Lsno, Msgfl, Datim, Messu, Itmaxp, Gppm, Brxpfg, Crxpfg, Forpfg, Tmp, Moistm, &
      & Soilm, Ppm, Layid, Kplp, Puptfg, Puptg, Pmxrat, Wiltpt, Smst, Pdefc, Pwcnt, &
      & Pecnt, Pho, Phorxf)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform reactions on phosphorus forms

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Itmaxp
   REAL, INTENT(IN), DIMENSION(6) :: Gppm
   INTEGER, INTENT(IN) :: Brxpfg
   INTEGER, INTENT(IN) :: Crxpfg
   INTEGER, INTENT(IN) :: Forpfg
   REAL, INTENT(IN) :: Tmp
   REAL, INTENT(IN) :: Moistm
   REAL, INTENT(IN) :: Soilm
   REAL, INTENT(IN), DIMENSION(8) :: Ppm
   CHARACTER(4), INTENT(IN) :: Layid
   REAL, INTENT(IN) :: Kplp
   INTEGER, INTENT(IN) :: Puptfg
   REAL, INTENT(IN) :: Puptg
   REAL, INTENT(IN) :: Pmxrat
   REAL, INTENT(IN) :: Wiltpt
   REAL, INTENT(IN) :: Smst
   REAL, INTENT(INOUT) :: Pdefc
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Pwcnt
   INTEGER, INTENT(INOUT), DIMENSION(1) :: Pecnt
   REAL, INTENT(INOUT), DIMENSION(4) :: Pho
   REAL, INTENT(INOUT), DIMENSION(5) :: Phorxf

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LSNO   - line number in the opn sequence block of uci
   !     MSGFL  - fortran unit number of HSPF message file
   !     DATIM  - date and time of day
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     ITMAXP - maximum number of iterations allowed for convergence of
   !              Freundlich method for phosphate adsorption/desorption
   !     GPPM   - general phosphorus parameters
   !     BRXPFG - flag indicating whether biological reaction fluxes are
   !              recalculated this interval
   !     CRXPFG - flag indicating whether chemical reaction fluxes are
   !              recalculated this interval (adsorption/desorption)
   !     FORPFG - flag indicating which method is used to calculate adsorption/
   !              desorption - 1: first-order rates; 2: single-valued Freundlich
   !     TMP    - soil temperature in this layer
   !     MOISTM - soil moisture in this layer (lb or kg)
   !     SOILM  - soil mass of this layer (lb or kg)
   !     PPM    - phosphorus parameters for this layer
   !     LAYID  - character identifier for this layer
   !     KPLP   - first-order plant-uptake parameter for this layer
   !     PUPTFG - flag indicating which method is used to calculate plant uptake
   !              0: first-order rate; 1: yield-based algorithm
   !     PUPTG  - plant uptake target for this layer (PUPTFG= 1)
   !     PMXRAT - ratio of maximum plant uptake to target uptake (PUPTFG= 1)
   !     WILTPT - wilting point: soil moisture cutoff for plant uptake for this
   !              layer (PUPTFG= 1)
   !     SMST   - soil moisture storage in inches
   !     PDEFC  - cumulative plant uptake deficit for this layer (PUPTFG= 1)
   !     PWCNT  - warning counts
   !     PECNT  - error count
   !     PHO    - storages of each species of phosphorus in this layer
   !     PHORXF - current reaction fluxes for this layer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(4), DIMENSION(5), SAVE :: po4id

   !  + + + LOCAL VARIABLES + + +
   REAL :: adsp4, cmaxp4, desp4, dif35, frac, immp4, kadp, kdsp, kf1p, kimp, kimpk, kmp, kmpk, &
         & kplpk, maxupt, minzop, n1ip, orgp, p4ad, p4cy, p4su, pltp, tfrac, thkadp, thkdsp, &
         & thkimp, thkmp, thplp, torgp, tp4ad, tp4su, tpo4, utp4, utp4tg, xfixp4, xmaxp4
   CHARACTER(4) :: chstr
   CHARACTER(1), DIMENSION(4) :: chstr1
   INTEGER :: i4, sclu, sgrp

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA po4id/"PHOS", "PHAT", "E   ", "    ", "    "/

   !  + + + EXTERNALS + + +
   EXTERNAL firord, omsg, omstc, omstd, omsti, omstr, sv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   sclu = 311
   !     assign values to local variables where necessary
   !     general parameters
   thplp = Gppm(1)
   thkdsp = Gppm(2)
   thkadp = Gppm(3)
   thkimp = Gppm(4)
   thkmp = Gppm(5)
   cmaxp4 = Gppm(6)

   !     layer specific parameters
   kdsp = Ppm(1)
   kadp = Ppm(2)
   kimp = Ppm(3)
   kmp = Ppm(4)
   xfixp4 = Ppm(5)
   xmaxp4 = Ppm(6)
   kf1p = Ppm(7)
   n1ip = Ppm(8)

   !     layer specific storages of phosphorus
   orgp = Pho(1)
   p4ad = Pho(2)
   p4su = Pho(3)
   pltp = Pho(4)

   !     layer specific reaction fluxes
   adsp4 = Phorxf(1)
   desp4 = Phorxf(2)
   minzop = Phorxf(3)
   immp4 = Phorxf(4)
   utp4 = Phorxf(5)

   IF (Crxpfg == 1) THEN
      !       chemical (adsorption/desorption) fluxes are
      !       recalculated this interval
      IF (Forpfg/=1) THEN
         !         phosphate is adsorbed/desorbed by first order kinetics
         !         with this method the adsorption/desorption fluxes are
         !         calculated every cnump intervals in units of the basic
         !         simulation interval (mass/area-ivl); the updating of the
         !         storages is done every interval

         CALL firord(Tmp, Moistm, kdsp, kadp, thkdsp, thkadp, p4su, p4ad, adsp4, desp4)
      ELSE
         !         phosphate is adsorbed/desorbed using the single value
         !         freundlich method
         !         with this method the adsorption/desorption is instantaneous
         !         and is done every cnump intervals.  because this method is
         !         instantaneous, no updating of the storages is done during
         !         intermediate intervals

         !         total phosphate
         tpo4 = p4ad + p4su

         CALL sv(Moistm, Soilm, tpo4, xfixp4, cmaxp4, xmaxp4, kf1p, n1ip, Lsno, Messu, Msgfl, &
               & Datim, Itmaxp, po4id, Layid, p4su, Pecnt(1), p4cy, p4ad)

         !         zero fluxes since this method is based on
         !         instantaneous equilibrium
         adsp4 = 0.0
         desp4 = 0.0

         !         any crystalline phosphate formed is considered adsorbed
         p4ad = p4ad + p4cy

      END IF

   END IF

   IF (Brxpfg == 1) THEN
      !       biochemical transformation fluxes are recalculated
      !       this interval

      IF ((Tmp > 4.0) .AND. (Moistm > 100.0)) THEN
         !         there is sufficient soil layer temperature (in deg c)
         !         and moisture for biochemical transformations to occur

         IF (Tmp < 35.0) THEN
            !           soil layer temperature in deg c is less than
            !           optimum, modify inputted first order reaction rates
            !           decrease the inputted first order reaction rates
            !           by the modified arrenhius equation
            dif35 = Tmp - 35.0
            kimpk = kimp * thkimp**dif35
            kmpk = kmp * thkmp**dif35
            !             first order plant uptake
            IF (Puptfg == 0) kplpk = Kplp * thplp**dif35
         ELSE
            !           soil layer temperature in deg c is at optimum,
            !           use inputted first order reaction rates
            kimpk = kimp
            kmpk = kmp
            !             first order plant uptake
            IF (Puptfg == 0) kplpk = Kplp
         END IF

         !         recompute transformation fluxes.  this is done every
         !         bnump intervals in units of the basic simulation
         !         interval (mass/area-ivl); however, the updating
         !         of the storages is done every interval

         !         organic phosphorus mineralization
         minzop = orgp * kmpk

         !         phosphorus immobilization
         immp4 = p4su * kimpk

         IF (Puptfg == 0) THEN
            !           plant uptake is first-order

            !           plant uptake of phosphate
            utp4 = p4su * kplpk

         ELSE IF (Puptfg == 1) THEN
            !           plant uptake is yield-based

            IF (Smst >= Wiltpt) THEN
               !             soil moisture is at or above wilting point

               !             try to take up optimum target plus seasonal deficit
               utp4tg = Puptg + Pdefc

               !             make sure maximum rate is not exceeded
               maxupt = Puptg * Pmxrat
               !               reduce to maximum rate
               IF (utp4tg > maxupt) utp4tg = maxupt
            ELSE
               !             soil moisture is below wilting point
               utp4tg = 0.0
            END IF
            !           attempt to take up entire target
            utp4 = utp4tg
         END IF
      ELSE
         !         there are no biochemical transformations occurring due
         !         to either low temperatures or low moisture
         !         zero fluxes
         minzop = 0.0
         immp4 = 0.0
         utp4 = 0.0
         utp4tg = 0.0
      END IF
      !       biochemical fluxes are not recalculated
   ELSE IF (Puptfg == 1) THEN
      !         restore local target for yield-based
      utp4tg = utp4
   END IF

   !     update all storages to account for fluxes - done every
   !     interval; check and fix any storages that may be negative

   !     initalize the fraction used to change any negative storages
   !     that may have been computed; frac also acts as a flag
   !     indicating negative storages were projected (when < 1.0)
   frac = 1.0

   !     calculate temporary organic phosphorus in storage
   torgp = orgp - minzop + immp4

   IF (torgp < 0.0) THEN
      !       negative storage value is unrealistic
      !       calculate that fraction of the flux that is
      !       needed to make the storage zero
      frac = orgp / (orgp - torgp)

      !       write a warning that the organic phosphorus value will
      !       be fixed up so that it does not go negative

      CALL omstd(Datim)
      CALL omsti(Lsno)
      CALL omstr(frac)
      CALL omstr(orgp)
      CALL omstr(torgp)
      CALL omstr(minzop)
      CALL omstr(immp4)
      chstr = Layid
      CALL omstc(i4, chstr1)
      sgrp = 1
      CALL omsg(Messu, Msgfl, sclu, sgrp, Pwcnt(3))

   END IF

   !     calculate temporary adsorbed phosphorus in storage
   tp4ad = p4ad - desp4 + adsp4

   IF (tp4ad < 0.0) THEN
      !       negative storage value is unrealistic
      !       calculate that fraction of the flux that is
      !       needed to make the storage zero
      tfrac = p4ad / (p4ad - tp4ad)

      !       keep the smaller fraction; the smaller fraction
      !       of the fluxes will make all the storages either zero
      !       or positive
      IF (tfrac < frac) frac = tfrac

      !       write a warning that the adsorbed value of phosphate will
      !       be fixed up so that it does not go negative

      CALL omstd(Datim)
      CALL omsti(Lsno)
      CALL omstr(frac)
      CALL omstr(p4ad)
      CALL omstr(tp4ad)
      CALL omstr(adsp4)
      CALL omstr(desp4)
      chstr = Layid
      CALL omstc(i4, chstr1)
      sgrp = 2
      CALL omsg(Messu, Msgfl, sclu, sgrp, Pwcnt(4))

   END IF

   !     calculate temporary solution phosphorus in storage
   tp4su = p4su + desp4 + minzop - (adsp4 + immp4 + utp4)

   IF (tp4su < 0.0) THEN
      !       negative storage value is unrealistic
      !       calculate that fraction of the flux that is
      !       needed to make the storage zero
      tfrac = p4su / (p4su - tp4su)

      !       keep the smaller fraction; the smaller fraction
      !       of the fluxes will make all the storages either zero
      !       or positive
      IF (tfrac < frac) frac = tfrac

      !       write a warning that the solution value of phosphate will
      !       be fixed up so that it does not go negative

      CALL omstd(Datim)
      CALL omsti(Lsno)
      CALL omstr(frac)
      CALL omstr(p4su)
      CALL omstr(tp4su)
      CALL omstr(adsp4)
      CALL omstr(desp4)
      CALL omstr(minzop)
      CALL omstr(immp4)
      CALL omstr(utp4)
      chstr = Layid
      CALL omstc(i4, chstr1)
      sgrp = 3
      CALL omsg(Messu, Msgfl, sclu, sgrp, Pwcnt(5))

   END IF

   IF (frac >= 1.0) THEN
      !       no storages have gone negative; use the temporary values
      orgp = torgp
      p4ad = tp4ad
      p4su = tp4su
   ELSE
      !       at least one of the storages has gone negative
      !       use frac to adjust the fluxes to make all the storages
      !       zero or positive
      frac = frac * 0.99
      immp4 = immp4 * frac
      minzop = minzop * frac
      adsp4 = adsp4 * frac
      desp4 = desp4 * frac
      utp4 = utp4 * frac

      !       recalculate the storages
      orgp = orgp - minzop + immp4
      p4ad = p4ad + adsp4 - desp4
      p4su = p4su + desp4 + minzop - (adsp4 + immp4 + utp4)

   END IF

   !     accumulate plant phosphorus storage
   pltp = pltp + utp4

   IF (Puptfg == 1) THEN
      !       accumulate any deficit
      Pdefc = Pdefc + Puptg - utp4
      !         deficit has been erased
      IF (Pdefc < 1.0E-06) Pdefc = 0.0
   END IF

   !     reassign storages to "permanent" array
   Pho(1) = orgp
   Pho(2) = p4ad
   Pho(3) = p4su
   Pho(4) = pltp

   !     reassign fluxes to "permanent" array
   Phorxf(1) = adsp4
   Phorxf(2) = desp4
   Phorxf(3) = minzop
   Phorxf(4) = immp4
   Phorxf(5) = utp4

END SUBROUTINE phorxn


SUBROUTINE phospb
   USE hspf_scratch_cplph, ONLY: &
         ivl1, &
         orpmn, &
         orpmnx, &
         osdpfp, &
         p4imb, &
         p4imbx, &
         phaddr, &
         phaddx, &
         phadep, &
         phadpx, &
         phadwt, &
         phadwx, &
         phoif, &
         phoifx, &
         popfp, &
         pophos, &
         puptg, &
         puptgx, &
         sdpfp, &
         sedp, &
         sosedp, &
         ssp4s, &
         ssp4sx, &
         tsp4s, &
         tsp4sx
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section PHOS.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHOS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section phos
   DO j = 1, 2
      IF (SDpfp(j) >= 1) PAd(SDpfp(j) + IVl1) = SEdp(j)

      DO i = 1, 2
         IF (PHaddx(j, i) >= 1) PAd(PHaddx(j, i) + IVl1) = PHaddr(j, i)
         IF (PHadwx(j, i) >= 1) PAd(PHadwx(j, i) + IVl1) = PHadwt(j, i)
         IF (PHadpx(j, i) >= 1) PAd(PHadpx(j, i) + IVl1) = PHadep(j, i)
      END DO
   END DO

   DO j = 1, 5
      IF (TSp4sx(j) >= 1) PAd(TSp4sx(j) + IVl1) = TSp4s(j)

      IF (P4imbx(j) >= 1) PAd(P4imbx(j) + IVl1) = P4imb(j)

      IF (ORpmnx(j) >= 1) PAd(ORpmnx(j) + IVl1) = ORpmn(j)
   END DO

   DO j = 1, 3
      IF (SSp4sx(j) >= 1) PAd(SSp4sx(j) + IVl1) = SSp4s(j)

      IF (PHoifx(j) >= 1) PAd(PHoifx(j) + IVl1) = PHoif(j, 1)
   END DO

   DO j = 1, 4
      IF (PUptgx(j) >= 1) PAd(PUptgx(j) + IVl1) = PUptg(j)
   END DO

   IF (OSdpfp >= 1) PAd(OSdpfp + IVl1) = SOsedp

   IF (POpfp >= 1) PAd(POpfp + IVl1) = POphos

END SUBROUTINE phospb


SUBROUTINE phospt
   USE hspf_scratch_cplph, ONLY: &
         ap, &
         apfp, &
         ip, &
         ipfp, &
         ivl1, &
         lp, &
         lpfp, &
         pdfct, &
         pdfctx, &
         sp, &
         spfp, &
         totpho, &
         tp, &
         tpfp, &
         tphfp, &
         tpho, &
         tphofp, &
         up, &
         upfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section PHOS.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHOS2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section phos
   DO j = 1, 4
      IF (SPfp(j) >= 1) PAd(SPfp(j) + IVl1) = SP(j)

      IF (UPfp(j) >= 1) PAd(UPfp(j) + IVl1) = UP(j)

      IF (LPfp(j) >= 1) PAd(LPfp(j) + IVl1) = LP(j)

      IF (APfp(j) >= 1) PAd(APfp(j) + IVl1) = AP(j)

      IF (TPfp(j) >= 1) PAd(TPfp(j) + IVl1) = TP(j)
   END DO

   DO j = 1, 5
      IF (PDfctx(j) >= 1) PAd(PDfctx(j) + IVl1) = PDfct(j)

      IF (TPhfp(j) >= 1) PAd(TPhfp(j) + IVl1) = TPho(j)
   END DO

   IF (IPfp >= 1) PAd(IPfp + IVl1) = IP

   IF (TPhofp >= 1) PAd(TPhofp + IVl1) = TOtpho

END SUBROUTINE phospt
