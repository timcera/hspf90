SUBROUTINE pnitr
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         file => crinv2_file, &
         outlev => crinv2_outlev
   USE hspf_scratch_cplni, ONLY: &
         aanufm, &
         acsatn, &
         agpltn, &
         akiamm, &
         akinim, &
         akplnm, &
         akrbnm, &
         aksatn, &
         akuamm, &
         akunim, &
         alpnfg, &
         amvofg, &
         amvopm, &
         an, &
         andfc, &
         anpm, &
         anrxf, &
         anuptm, &
         anutf, &
         aornpm, &
         bivln, &
         bnprfm, &
         bnumn, &
         civln, &
         cnumn, &
         crpdat, &
         crpday, &
         crpfrc, &
         delt60, &
         forafg, &
         gnpm, &
         in, &
         kpln, &
         kranm, &
         kretan, &
         kretbn, &
         lanufm, &
         lcsatn, &
         littrn, &
         lkiamm, &
         lkinim, &
         lkplnm, &
         lkrbnm, &
         lksatn, &
         lkuamm, &
         lkunim, &
         ln, &
         lndfc, &
         lnpm, &
         lnprfm, &
         lnrxf, &
         lnuptm, &
         lornpm, &
         lsno, &
         messu, &
         msgfl, &
         ncfx10, &
         ncfx11, &
         ncfx12, &
         ncrp, &
         nday, &
         necnt, &
         niacnm, &
         niadfg, &
         niafxm, &
         nitfg, &
         nitif, &
         nuptfg, &
         nuptfm, &
         nuptg, &
         nwcnt, &
         nyldpm, &
         pestfg, &
         pswcnt, &
         sanufm, &
         scsatn, &
         skiamm, &
         skinim, &
         skplnm, &
         skrbnm, &
         skrlnm, &
         sksatn, &
         skuamm, &
         skunim, &
         sn, &
         sndfc, &
         snpm, &
         snrxf, &
         snuptm, &
         soild, &
         soilm, &
         sornpm, &
         tn, &
         tndfc, &
         tnit, &
         totnit, &
         uanufm, &
         ucsatn, &
         ukiamm, &
         ukinim, &
         ukplnm, &
         ukrbnm, &
         ukrlnm, &
         uksatn, &
         ukuamm, &
         ukunim, &
         un, &
         undfc, &
         unpm, &
         unrxf, &
         unuptm, &
         uornpm, &
         uunits, &
         vnprfg, &
         vnutfg, &
         wiltpt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section nitr

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NITR1 + + +

   !  + + + SAVES + + +
   REAL, SAVE :: toler

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(60) :: headg
   INTEGER :: i, i0, i00, i1, i2, i2a, i2b, i3, i4, i4a, i4b, i5, k, l, n, retcod, sclu, sgrp
   REAL, DIMENSION(6) :: lan, lin, lln, lsn, ltn, lun
   REAL :: ltotn, r0, sumfrc

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA toler/1.0E-5/

   !  + + + EXTERNALS + + +
   EXTERNAL cyldpm, firstp, itable, mdatbl, omsg, omsti, omstr, plntpm, rtable, soldat, storge, &
         & svalp, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 310

   i00 = 0
   i0 = 0
   r0 = 0.0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i5 = 5
   IF (OUtlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION NITR")
   END IF

   !     initialize reaction fluxes
   i = 16
   CALL zipr(i, r0, SNrxf)
   CALL zipr(i, r0, UNrxf)
   CALL zipr(i, r0, LNrxf)
   CALL zipr(i, r0, ANrxf)

   !     initialize month-data input
   i = 72
   CALL zipr(i, r0, NIafxm)
   CALL zipr(i, r0, NIacnm)

   !     initialize atmospheric deposition fluxes
   i = 30
   CALL zipr(i, r0, NCfx10)
   CALL zipr(i, r0, NCfx11)

   !     initialize yield-based plant uptake fluxes and targets
   SNdfc = 0.0
   UNdfc = 0.0
   LNdfc = 0.0
   ANdfc = 0.0
   TNdfc = 0.0
   i = 4
   CALL zipr(i, r0, NUptg)
   i = 25
   CALL zipr(i, r0, NCfx12)

   !     initialize special action accumulators
   i = 20
   CALL zipr(i, r0, NItif)

   MSgfl = FIle(15)

   !     warning and error message counter initialization
   NWcnt(1) = 0
   NWcnt(2) = 0
   NWcnt(3) = 0
   NWcnt(4) = 0
   NWcnt(5) = 0
   NWcnt(6) = 0
   NEcnt(1) = 0

   !     heading for printing out total storages in surface, upper,
   !     lower, and active groundwater layers
   headg(1:30) = "     LORGN      AMAD      AMSU"
   headg(31:60) = "       NO3      PLTN     RORGN"

   IF (PEstfg == 0) THEN
      !       read in pesticide warning offsets, because some of those
      !       warnings are also used by nitr
      PSwcnt(1) = 0
      PSwcnt(2) = 0
      PSwcnt(3) = 0
      PSwcnt(4) = 0
      PSwcnt(5) = 0
      PSwcnt(6) = 0
      !       read in soil data - table type soil-data
      CALL soldat(UUnits, SOilm, SOild)
   END IF

   !     table-type nit-flags
   i2a = 99
   i4a = 10
   CALL itable(i2a, i1, i4a, UUnits, NItfg)

   !     get atmospheric deposition flags - table-type nit-ad-flags
   i2a = 100
   i4a = 12
   CALL itable(i2a, i1, i4a, UUnits, NIadfg)

   !     read in month-data tables where necessary
   DO i = 1, 3
      DO l = 1, 2
         n = 4 * (i - 1) + 2 * (l - 1) + 1
         IF (NIadfg(n) > 0) THEN
            !           monthly flux must be read
            CALL mdatbl(NIadfg(n), NIafxm(1, i, l), retcod)
            !           convert units to internal - not done by MDATBL
            !           from lb/ac.day to lb/ac.ivl or from kg/ha.day to kg/ha.ivl
            DO k = 1, 12
               NIafxm(k, i, l) = NIafxm(k, i, l) * DElt60 / 24.0
            END DO
         END IF
         IF (NIadfg(n + 1) > 0) THEN
            !           monthly ppn conc must be read
            CALL mdatbl(NIadfg(n + 1), NIacnm(1, i, l), retcod)
            !           convert units to internal - not done by MDATBL
            IF (UUnits == 1) THEN
               !             convert from mg/l to lb/ac.in
               DO k = 1, 12
                  NIacnm(k, i, l) = NIacnm(k, i, l) * 0.226635
               END DO
            ELSE IF (UUnits == 2) THEN
               !             convert from mg/l to kg/ha.in
               DO k = 1, 12
                  NIacnm(k, i, l) = NIacnm(k, i, l) * 0.01
               END DO
            END IF
         END IF
      END DO
   END DO

   IF (NUptfg == 0) THEN
      !       get first order plant uptake parameters
      i2a = 101
      i2b = 102
      CALL plntpm(MEssu, VNutfg, i2a, UUnits, DElt60, OUtlev, i2b, KPln, SKplnm, UKplnm, LKplnm, &
            & AKplnm)
   ELSE IF (NUptfg == 1) THEN
      !       get yield-based plant uptake parameters

      !       get nitrogen parameters - table-type nit-yield
      i2a = 114
      i4a = 2
      CALL rtable(i2a, i1, i4a, UUnits, NYldpm)

      !       get crop and soil parameters
      CALL cyldpm(MEssu, MSgfl, UUnits, OUtlev, NDay, SOild, ECount, WIltpt, NCrp, CRpdat, CRpday, &
            & CRpfrc)

      !       get monthly total uptake fractions - table-type mon-nupt-fr1
      i2a = 115
      i4a = 12
      CALL rtable(i2a, i1, i4a, UUnits, NUptfm)

      !       check fractions for consistency
      sumfrc = 0.0
      DO i = 1, 12
         sumfrc = sumfrc + NUptfm(i)
      END DO
      IF (abs(sumfrc - 1.0) > toler) THEN
         !         error - fractions must sum to unity
         CALL omsti(LSno)
         CALL omstr(sumfrc)
         sgrp = 5
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF

      !       get monthly layer uptake fractions - table-type mon-nupt-fr2
      i2a = 116
      i4a = 12
      CALL rtable(i2a, i1, i4a, UUnits, SNuptm)
      CALL rtable(i2a, i2, i4a, UUnits, UNuptm)
      CALL rtable(i2a, i3, i4a, UUnits, LNuptm)
      CALL rtable(i2a, i4, i4a, UUnits, ANuptm)

      !       check each month that fractions sum to unity
      DO i = 1, 12
         sumfrc = SNuptm(i) + UNuptm(i) + LNuptm(i) + ANuptm(i)
         IF ((abs(sumfrc - 1.0) > toler) .AND. (NUptfm(i) > 0.0)) THEN
            !           error - fractions don't sum to unity when there is uptake
            CALL omsti(LSno)
            CALL omsti(i)
            CALL omstr(sumfrc)
            sgrp = 6
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
      END DO

   ELSE IF ((NUptfg == 2) .OR. (NUptfg == -2)) THEN
      !       get saturation-kinetics plant uptake and immobilizaton parameters
      IF (VNutfg == 0) THEN
         !         get maximum rate constants - table-type nit-upimkmax
         i2a = 107
         i4a = 4

         !         surface layer
         i = 1
         CALL rtable(i2a, i, i4a, UUnits, SKsatn)

         !         upper layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 2
         CALL rtable(i2a, i, i4a, UUnits, UKsatn)

         !         lower layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 3
         CALL rtable(i2a, i, i4a, UUnits, LKsatn)

         !         active groundwater layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 4
         CALL rtable(i2a, i, i4a, UUnits, AKsatn)

         !         convert units from mg/l/day to mg/l/ivl
         DO i = 1, 4
            SKsatn(i) = SKsatn(i) * DElt60 / 24.0
            UKsatn(i) = UKsatn(i) * DElt60 / 24.0
            LKsatn(i) = LKsatn(i) * DElt60 / 24.0
            AKsatn(i) = AKsatn(i) * DElt60 / 24.0
         END DO
      ELSE
         !         get monthly rate constants

         !         get monthly nitrate uptake maximum rates - table-type mon-nitupni
         i2a = 109
         i4a = 12

         !         surface layer
         i = 1
         CALL rtable(i2a, i, i4a, UUnits, SKunim)

         !         upper layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 2
         CALL rtable(i2a, i, i4a, UUnits, UKunim)

         !         lower layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 3
         CALL rtable(i2a, i, i4a, UUnits, LKunim)

         !         active groundwater layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 4
         CALL rtable(i2a, i, i4a, UUnits, AKunim)

         !         convert units from mg/l/day to mg/l/ivl
         DO i = 1, 12
            SKunim(i) = SKunim(i) * DElt60 / 24.0
            UKunim(i) = UKunim(i) * DElt60 / 24.0
            LKunim(i) = LKunim(i) * DElt60 / 24.0
            AKunim(i) = AKunim(i) * DElt60 / 24.0
         END DO

         !         get monthly ammonia uptake maximum rates - table-type mon-nitupam
         i2a = 110
         i4a = 12

         !         surface layer
         i = 1
         CALL rtable(i2a, i, i4a, UUnits, SKuamm)

         !         upper layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 2
         CALL rtable(i2a, i, i4a, UUnits, UKuamm)

         !         lower layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 3
         CALL rtable(i2a, i, i4a, UUnits, LKuamm)

         !         active groundwater layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 4
         CALL rtable(i2a, i, i4a, UUnits, AKuamm)

         !         convert units from mg/l/day to mg/l/ivl
         DO i = 1, 12
            SKuamm(i) = SKuamm(i) * DElt60 / 24.0
            UKuamm(i) = UKuamm(i) * DElt60 / 24.0
            LKuamm(i) = LKuamm(i) * DElt60 / 24.0
            AKuamm(i) = AKuamm(i) * DElt60 / 24.0
         END DO

         !         get monthly nitrate immobilization maximum rates - table-type
         !         mon-nitimni
         i2a = 111
         i4a = 12

         !         surface layer
         i = 1
         CALL rtable(i2a, i, i4a, UUnits, SKinim)

         !         upper layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 2
         CALL rtable(i2a, i, i4a, UUnits, UKinim)

         !         lower layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 3
         CALL rtable(i2a, i, i4a, UUnits, LKinim)

         !         active groundwater layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 4
         CALL rtable(i2a, i, i4a, UUnits, AKinim)

         !         convert units from mg/l/day to mg/l/ivl
         DO i = 1, 12
            SKinim(i) = SKinim(i) * DElt60 / 24.0
            UKinim(i) = UKinim(i) * DElt60 / 24.0
            LKinim(i) = LKinim(i) * DElt60 / 24.0
            AKinim(i) = AKinim(i) * DElt60 / 24.0
         END DO

         !         get monthly ammonia immobilization maximum rates - table-type
         !         mon-nitimam
         i2a = 112
         i4a = 12

         !         surface layer
         i = 1
         CALL rtable(i2a, i, i4a, UUnits, SKiamm)

         !         upper layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 2
         CALL rtable(i2a, i, i4a, UUnits, UKiamm)

         !         lower layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 3
         CALL rtable(i2a, i, i4a, UUnits, LKiamm)

         !         active groundwater layer
         !           use different table for each layer
         IF (NUptfg == 2) i = 4
         CALL rtable(i2a, i, i4a, UUnits, AKiamm)

         !         convert units from mg/l/day to mg/l/ivl
         DO i = 1, 12
            SKiamm(i) = SKiamm(i) * DElt60 / 24.0
            UKiamm(i) = UKiamm(i) * DElt60 / 24.0
            LKiamm(i) = LKiamm(i) * DElt60 / 24.0
            AKiamm(i) = AKiamm(i) * DElt60 / 24.0
         END DO
      END IF

      !       get half-saturation constants - table-type nit-upimcsat
      i2a = 108
      i4a = 4

      !       surface layer
      i = 1
      CALL rtable(i2a, i, i4a, UUnits, SCsatn)

      !       upper layer
      !         use different table for each layer
      IF (NUptfg == 2) i = 2
      CALL rtable(i2a, i, i4a, UUnits, UCsatn)

      !       lower layer
      !         use different table for each layer
      IF (NUptfg == 2) i = 3
      CALL rtable(i2a, i, i4a, UUnits, LCsatn)

      !       active groundwater layer
      !         use different table for each layer
      IF (NUptfg == 2) i = 4
      CALL rtable(i2a, i, i4a, UUnits, ACsatn)
   END IF

   IF (ALpnfg == 1) THEN
      !       get parameters for aboveground plant uptake
      IF (VNutfg == 0) THEN
         !         get constant values - table-type nit-agutf
         i2a = 125
         i4a = 4
         CALL rtable(i2a, i1, i4a, UUnits, ANutf)
      ELSE
         !         get monthly values- table-type mon-nitagutf
         i2a = 126
         i4a = 12
         CALL rtable(i2a, i1, i4a, UUnits, SAnufm)
         CALL rtable(i2a, i2, i4a, UUnits, UAnufm)
         CALL rtable(i2a, i3, i4a, UUnits, LAnufm)
         CALL rtable(i2a, i4, i4a, UUnits, AAnufm)
      END IF
   END IF

   IF (AMvofg > 0) THEN
      !       get parameters for ammonia volatilization - table-type nit-amvolat
      i2a = 113
      i4a = 6
      CALL rtable(i2a, i1, i4a, UUnits, AMvopm)

      !       convert units of rates from 1/day to 1/ivl
      DO i = 1, 4
         AMvopm(i) = AMvopm(i) * DElt60 / 24.0
      END DO
   END IF

   IF (VNprfg == 0) THEN
      !       get constant rates for below-ground plant return
      !       table-type nit-bgplret
      i2a = 118
      i4a = 5
      CALL rtable(i2a, i1, i4a, UUnits, KRetbn)
      !       convert units of rates from 1/day to 1/ivl
      DO i = 1, 4
         KRetbn(i) = KRetbn(i) * DElt60 / 24.0
      END DO
      IF (ALpnfg == 1) THEN
         !         get constant rates for above-ground plant return
         !         table-type nit-agplret
         i2a = 119
         i4a = 4
         CALL rtable(i2a, i1, i4a, UUnits, KRetan)
         !         convert units of rates from 1/day to 1/ivl
         DO i = 1, 3
            KRetan(i) = KRetan(i) * DElt60 / 24.0
         END DO
      END IF
   ELSE
      !       get monthly rates for plant return

      !       below-ground return rates - table-type mon-npretbg
      i2a = 120
      i4a = 12
      CALL rtable(i2a, i1, i4a, UUnits, SKrbnm)
      CALL rtable(i2a, i2, i4a, UUnits, UKrbnm)
      CALL rtable(i2a, i3, i4a, UUnits, LKrbnm)
      CALL rtable(i2a, i4, i4a, UUnits, AKrbnm)
      !       convert units of rates from 1/day to 1/ivl
      DO i = 1, 12
         SKrbnm(i) = SKrbnm(i) * DElt60 / 24.0
         UKrbnm(i) = UKrbnm(i) * DElt60 / 24.0
         LKrbnm(i) = LKrbnm(i) * DElt60 / 24.0
         AKrbnm(i) = AKrbnm(i) * DElt60 / 24.0
      END DO

      !       below-ground return refractory fractions - table-type mon-npretfbg
      i2a = 123
      i4a = 12
      CALL rtable(i2a, i1, i4a, UUnits, BNprfm)

      IF (ALpnfg == 1) THEN
         !         get above-ground and litter return rates

         !         above-ground return rates - table-type mon-npretag
         i2a = 121
         i4a = 12
         CALL rtable(i2a, i1, i4a, UUnits, KRanm)

         !         litter return rates - table-type mon-npretli
         i2a = 122
         i4a = 12
         CALL rtable(i2a, i1, i4a, UUnits, SKrlnm)
         CALL rtable(i2a, i2, i4a, UUnits, UKrlnm)
         DO i = 1, 12
            KRanm(i) = KRanm(i) * DElt60 / 24.0
            SKrlnm(i) = SKrlnm(i) * DElt60 / 24.0
            UKrlnm(i) = UKrlnm(i) * DElt60 / 24.0
         END DO

         !         litter return refractory fractions - table-type mon-npretfli
         i2a = 124
         i4a = 12
         CALL rtable(i2a, i1, i4a, UUnits, LNprfm)
      END IF
   END IF

   !     get other parameters required to handle first-order reactions
   i2a = 103
   i2b = 104
   i4a = 10
   i4b = 7
   CALL firstp(OUtlev, UUnits, DElt60, i2a, i1, i4a, i2b, i0, i4b, CNumn, BNumn, LSno, MEssu, &
         & MSgfl, NWcnt(6), GNpm(1), SNpm(1), UNpm(1), LNpm(1), ANpm(1))
   !     check that no3utf and nh4utf sum to one
   sumfrc = GNpm(1) + GNpm(2)
   IF (abs(sumfrc - 1.0) > toler) THEN
      !       error - uptake fractions must sum to unity
      CALL omsti(LSno)
      CALL omstr(sumfrc)
      sgrp = 7
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   IF (FOrafg/=0) THEN
      !       get parameters to simulate ammonium ads/des using
      !       single-valued freundlich equation
      i2a = 105
      i2b = 106
      CALL svalp(OUtlev, MEssu, UUnits, i2a, i1, i2b, i0, GNpm(11), SNpm(8), UNpm(8), LNpm(8), &
            & ANpm(8))
   END IF

   !     get parameters for organic nitrogen table-type nit-orgpm
   i2a = 117
   i4a = 4
   CALL rtable(i2a, i1, i4a, UUnits, SOrnpm)
   CALL rtable(i2a, i2, i4a, UUnits, UOrnpm)
   CALL rtable(i2a, i3, i4a, UUnits, LOrnpm)
   CALL rtable(i2a, i4, i4a, UUnits, AOrnpm)

   !     state variables
   !     counters for indicating when reaction rates are to be recalculated
   BIvln = BNumn
   CIvln = CNumn

   !     initial storages
   i2a = 127
   i2b = 128
   i4a = 6
   i4b = 6
   CALL storge(MEssu, OUtlev, UUnits, i2a, i4a, headg, i2b, i4b, i0, i00, lsn, lun, lin, lln, lan, &
         & ltn, ltotn)

   !     copy surface, upper, lower, and groundwater inorganic and plant storages
   DO i = 2, 5
      SN(i) = lsn(i)
      UN(i) = lun(i)
      LN(i) = lln(i)
      AN(i) = lan(i)
   END DO

   !     partition organic N storages

   !     surface layer
   IF (SOrnpm(1) > 1.0E15) THEN
      !       infinity - all labile is adsorbed
      SN(6) = 0.0
   ELSE
      !       partition labile
      SN(6) = lsn(1) / (SOrnpm(1) + 1)
   END IF
   SN(1) = lsn(1) - SN(6)
   IF (SOrnpm(2) > 1.0E15) THEN
      !       infinity - all refractory is adsorbed
      SN(8) = 0.0
   ELSE
      !       partition refractory
      SN(8) = lsn(6) / (SOrnpm(2) + 1)
   END IF
   SN(7) = lsn(6) - SN(8)

   !     upper layer
   IF (UOrnpm(1) > 1.0E15) THEN
      !       infinity - all labile is adsorbed
      UN(6) = 0.0
   ELSE
      !       partition labile
      UN(6) = lun(1) / (UOrnpm(1) + 1)
   END IF
   UN(1) = lun(1) - UN(6)
   IF (UOrnpm(2) > 1.0E15) THEN
      !       infinity - all refractory is adsorbed
      UN(8) = 0.0
   ELSE
      !       partition refractory
      UN(8) = lun(6) / (UOrnpm(2) + 1)
   END IF
   UN(7) = lun(6) - UN(8)

   !     lower layer
   IF (LOrnpm(1) > 1.0E15) THEN
      !       infinity - all labile is adsorbed
      LN(6) = 0.0
   ELSE
      !       partition labile
      LN(6) = lln(1) / (LOrnpm(1) + 1)
   END IF
   LN(1) = lln(1) - LN(6)
   IF (LOrnpm(2) > 1.0E15) THEN
      !       infinity - all refractory is adsorbed
      LN(8) = 0.0
   ELSE
      !       partition refractory
      LN(8) = lln(6) / (LOrnpm(2) + 1)
   END IF
   LN(7) = lln(6) - LN(8)

   !     active groundwater layer
   IF (AOrnpm(1) > 1.0E15) THEN
      !       infinity - all labile is adsorbed
      AN(6) = 0.0
   ELSE
      !       partition labile
      AN(6) = lan(1) / (AOrnpm(1) + 1)
   END IF
   AN(1) = lan(1) - AN(6)
   IF (AOrnpm(2) > 1.0E15) THEN
      !       infinity - all refractory is adsorbed
      AN(8) = 0.0
   ELSE
      !       partition refractory
      AN(8) = lan(6) / (AOrnpm(2) + 1)
   END IF
   AN(7) = lan(6) - AN(8)

   !     copy interflow and aboveground storages
   DO i = 1, 4
      IN(i) = lin(i)
   END DO
   IF (ALpnfg == 1) THEN
      !       above-ground storages turned on
      AGpltn = lin(5)
      LIttrn = lin(6)
   ELSE
      !       above-ground is zero
      AGpltn = 0.0
      LIttrn = 0.0
   END IF

   !     compute total storages
   DO i = 1, 8
      TN(i) = SN(i) + UN(i) + LN(i) + AN(i)
   END DO
   TN(3) = TN(3) + IN(1)
   TN(4) = TN(4) + IN(2)
   TN(6) = TN(6) + IN(3)
   TN(8) = TN(8) + IN(4)
   TN(5) = TN(5) + AGpltn + LIttrn

   TOtnit = 0.0
   CALL zipr(i5, r0, TNit)
   DO i = 1, 8
      TNit(1) = TNit(1) + SN(i)
      TNit(2) = TNit(1) + UN(i)
      TNit(4) = TNit(4) + LN(i)
      TNit(5) = TNit(5) + AN(i)
      TOtnit = TOtnit + TN(i)
   END DO
   TNit(3) = IN(1) + IN(2) + IN(3) + IN(4)

   IF (OUtlev > 1) THEN
      !       end processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION NITR")
   END IF

END SUBROUTINE pnitr


SUBROUTINE nitr
   USE hspf_scratch_cplni, ONLY: &
         aanufm, &
         acsatn, &
         agpltn, &
         agws, &
         akiamm, &
         akinim, &
         akpln, &
         akplnm, &
         akrbnm, &
         aksatn, &
         akuamm, &
         akunim, &
         akvol, &
         alpnfg, &
         alsm, &
         amimb, &
         amnit, &
         amupa, &
         amupb, &
         amvofg, &
         amvol, &
         an, &
         andfc, &
         anpm, &
         anrxf, &
         anuptg, &
         anuptm, &
         anutf, &
         aornpm, &
         apnutg, &
         bivln, &
         bnprfm, &
         bnumn, &
         civln, &
         cnumn, &
         crpdat, &
         crpday, &
         crpfrc, &
         datim, &
         day, &
         dayfg, &
         delt60, &
         denif, &
         fixnfg, &
         forafg, &
         frac, &
         fracfp, &
         gnpm, &
         in, &
         itmaxa, &
         ivl1, &
         kranm, &
         kretan, &
         kretbn, &
         lanufm, &
         lcsatn, &
         lgtfp, &
         lgtmp, &
         liams, &
         liamsx, &
         lino3, &
         lino3x, &
         lisdnx, &
         lisedn, &
         lisln, &
         lislnx, &
         lisrn, &
         lisrnx, &
         littrn, &
         lkiamm, &
         lkinim, &
         lkpln, &
         lkplnm, &
         lkrbnm, &
         lksatn, &
         lkuamm, &
         lkunim, &
         lkvol, &
         llsm, &
         ln, &
         lndfc, &
         lnpm, &
         lnprfm, &
         lnrxf, &
         lnuptg, &
         lnuptm, &
         lornpm, &
         lpnutg, &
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
         necnt, &
         nfixfx, &
         niacfp, &
         niacnm, &
         niaddr, &
         niadep, &
         niadfg, &
         niadwt, &
         niaffp, &
         niafxm, &
         niimb, &
         nitif, &
         niupa, &
         niupb, &
         nmxrat, &
         nuptfg, &
         nuptfm, &
         nuptgt, &
         nwcnt, &
         nxtmon, &
         ornmn, &
         pestfg, &
         ponh4, &
         ponitr, &
         pono3, &
         poorn, &
         prec, &
         precfp, &
         pstfg, &
         pswcnt, &
         refron, &
         retagn, &
         rtlbn, &
         rtlln, &
         rtrbn, &
         rtrln, &
         sanufm, &
         scsatn, &
         sedfg, &
         sedn, &
         skiamm, &
         skinim, &
         skpln, &
         skplnm, &
         skrbnm, &
         skrlnm, &
         sksatn, &
         skuamm, &
         skunim, &
         skvol, &
         slme, &
         slsm, &
         sltfp, &
         sltmp, &
         sn, &
         sndfc, &
         snpm, &
         snrxf, &
         snuptg, &
         snuptm, &
         sornpm, &
         sosdfp, &
         sosed, &
         sosedn, &
         spnutg, &
         ssams, &
         ssno3, &
         sssln, &
         sssrn, &
         stfg, &
         surs, &
         thvol, &
         tn, &
         tndfc, &
         tnit, &
         totnit, &
         trfvol, &
         tsams, &
         tsno3, &
         tssln, &
         tssrn, &
         uanufm, &
         ucsatn, &
         ukiamm, &
         ukinim, &
         ukpln, &
         ukplnm, &
         ukrbnm, &
         ukrlnm, &
         uksatn, &
         ukuamm, &
         ukunim, &
         ukvol, &
         ulsm, &
         ultfp, &
         ultmp, &
         un, &
         undfc, &
         unpm, &
         unrxf, &
         unuptg, &
         unuptm, &
         uornpm, &
         upnutg, &
         uzs, &
         vnprfg, &
         vnutfg, &
         wiltpt, &
         yr
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate nitrogen behavior in detail

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NITR2 + + +

   !  + + + SAVES + + +
   CHARACTER(4), DIMENSION(4), SAVE :: layid
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brxnfg, crxnfg, flgval, i, j, n, reqfg, tmpfg
   REAL :: fsd, moistm, niadcn, niadfx, retln
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA layid/"SURF", "UPPR", "LOWR", "GRND"/
   DATA tssub/1, 1/
   DATA optyp, secnam/"PERLND", "NITR  "/

   !  + + + EXTERNALS + + +
   EXTERNAL agrget, hreqts, nitrxn, sdfrac, sedmov, submov, topmov, yupini, yuptgt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tmpfg = 0
   !     check whether soil temperature is required
   IF (FOrafg == 0) tmpfg = 1

   !       get time series needed for agrichemical sections
   !       always do this if soil temp data is needed.
   !       the time series for the agri-chemical sections
   !       are already available
   IF ((PEstfg == 0) .OR. (tmpfg/=0)) CALL agrget(MEssu, MSgfl, DAtim, LSno, SEdfg, MStlfg, PStfg, &
         & tmpfg, IVl1, SOsdfp, MStfp, FRacfp, SLtfp, ULtfp, LGtfp, secnam, SOsed, MSt, FRac, SLtmp&
         , &
         & ULtmp, LGtmp)
   !THJ      PREC= PAD(PRECFP+IVL1)
   reqfg = 2
   tsnam = "PREC  "
   CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, PRec)

   !     get lateral inflows
   DO i = 1, 5
      IF (LIamsx(i) >= 1) THEN
         !         lateral inflow of solution ammonia
         LIams(i) = PAd(LIamsx(i) + IVl1)
      ELSE
         LIams(i) = 0.0
      END IF
      IF (LIno3x(i) >= 1) THEN
         !         lateral inflow of nitrate
         LIno3(i) = PAd(LIno3x(i) + IVl1)
      ELSE
         LIno3(i) = 0.0
      END IF
      IF (LIslnx(i) >= 1) THEN
         !         lateral inflow of solution labile organic n
         LIsln(i) = PAd(LIslnx(i) + IVl1)
      ELSE
         LIsln(i) = 0.0
      END IF
      IF (LIsrnx(i) >= 1) THEN
         !         lateral inflow of solution refractory organic n
         LIsrn(i) = PAd(LIsrnx(i) + IVl1)
      ELSE
         LIsrn(i) = 0.0
      END IF
   END DO

   DO i = 1, 3
      IF (LIsdnx(i) >= 1) THEN
         !         lateral inflow of sediment-associated n
         LIsedn(i) = PAd(LIsdnx(i) + IVl1)
      ELSE
         !         no lateral inflow
         LIsedn(i) = 0.0
      END IF
   END DO

   !     compute atmospheric deposition influx
   DO j = 1, 3
      DO i = 1, 2
         n = 4 * (j - 1) + 2 * (i - 1) + 1
         !         dry deposition
         IF (NIadfg(n) <= -1) THEN
            !           deposition input as a time series
            !THJ            NIADDR(J,I)= PAD(NIAFFP(J,I)+IVL1)
            reqfg = 4
            opfgnm = "NIADFG"
            tsnam = "NIADFX"
            tssub(1) = j
            tssub(2) = i
            CALL hreqts(NIaffp(j, i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, NIadfg(n), niadfx)
            NIaddr(j, i) = niadfx
         ELSE IF (NIadfg(n) >= 1) THEN
            !           deposition input as monthly values
            NIaddr(j, i) = dayval(NIafxm(MOn, j, i), NIafxm(NXtmon, j, i), DAy, NDays)
         ELSE
            !           no deposition
            NIaddr(j, i) = 0.0
         END IF
         !         wet deposition
         IF (NIadfg(n + 1) <= -1) THEN
            !           deposition input as a time series
            !THJ            NIADWT(J,I)= PREC*PAD(NIACFP(J,I)+IVL1)
            reqfg = 4
            opfgnm = "NIADFG"
            tsnam = "NIADWT"
            tssub(1) = j
            tssub(2) = i
            CALL hreqts(NIacfp(j, i), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, NIadfg(n + 1), niadcn)
            NIadwt(j, i) = PRec * niadcn
         ELSE IF (NIadfg(n + 1) >= 1) THEN
            !           deposition input as monthly values
            NIadwt(j, i) = PRec * dayval(NIacnm(MOn, j, i), NIacnm(NXtmon, j, i), DAy, NDays)
         ELSE
            !           no deposition
            NIadwt(j, i) = 0.0
         END IF
         NIadep(j, i) = NIaddr(j, i) + NIadwt(j, i)
      END DO
   END DO
   tssub(1) = 1
   tssub(2) = 1

   !     re-sum application accumulators in case a special action
   !     occurred this interval
   DO j = 1, 5
      NItif(4, j) = NItif(1, j) + NItif(2, j) + NItif(3, j)
   END DO

   !     determine when reactions should be done

   IF (BIvln == BNumn) THEN
      !       biochemical reaction fluxes are to be recalculated this
      !       interval
      !       set biochemical reaction flag on
      brxnfg = 1
      BIvln = 1
   ELSE
      !       biochemical reaction fluxes are not to be recalculated
      !       this interval
      BIvln = BIvln + 1
      brxnfg = 0
   END IF

   IF (CIvln == CNumn) THEN
      !       chemical reaction (adsorption/desorption) fluxes are
      !       to be calculated this interval
      !       set chemical (adsorption/desorption) reaction flag on
      crxnfg = 1
      CIvln = 1
   ELSE
      !       chemical reaction (adsorption/desorption) fluxes are not
      !       to be recalculated this interval
      CIvln = CIvln + 1
      crxnfg = 0
   END IF

   IF (DAyfg == 1) THEN
      !       it is the first interval of the day
      IF (VNprfg == 1) THEN
         !         plant return rate parameters are allowed to vary throughout
         !         the year - interpolate for daily value
         KRetbn(1) = dayval(SKrbnm(MOn), SKrbnm(NXtmon), DAy, NDays)
         KRetbn(2) = dayval(UKrbnm(MOn), UKrbnm(NXtmon), DAy, NDays)
         KRetbn(3) = dayval(LKrbnm(MOn), LKrbnm(NXtmon), DAy, NDays)
         KRetbn(4) = dayval(AKrbnm(MOn), AKrbnm(NXtmon), DAy, NDays)
         KRetbn(5) = dayval(BNprfm(MOn), BNprfm(NXtmon), DAy, NDays)
         IF (ALpnfg == 1) THEN
            !           above-ground compartments being simulated
            KRetan(1) = dayval(KRanm(MOn), KRanm(NXtmon), DAy, NDays)
            KRetan(2) = dayval(SKrlnm(MOn), SKrlnm(NXtmon), DAy, NDays)
            KRetan(3) = dayval(UKrlnm(MOn), UKrlnm(NXtmon), DAy, NDays)
            KRetan(4) = dayval(LNprfm(MOn), LNprfm(NXtmon), DAy, NDays)
         END IF
      END IF
      IF (VNutfg == 1) THEN
         !         plant uptake parameters are allowed to vary throughout the year
         !         interpolate for the daily value
         IF (ALpnfg == 1) THEN
            !           above-ground fractions
            ANutf(1) = dayval(SAnufm(MOn), SAnufm(NXtmon), DAy, NDays)
            ANutf(2) = dayval(UAnufm(MOn), UAnufm(NXtmon), DAy, NDays)
            ANutf(3) = dayval(LAnufm(MOn), LAnufm(NXtmon), DAy, NDays)
            ANutf(4) = dayval(AAnufm(MOn), AAnufm(NXtmon), DAy, NDays)
         END IF
         IF (NUptfg == 0) THEN
            !           first order plant uptake
            SKpln = dayval(SKplnm(MOn), SKplnm(NXtmon), DAy, NDays)
            UKpln = dayval(UKplnm(MOn), UKplnm(NXtmon), DAy, NDays)
            LKpln = dayval(LKplnm(MOn), LKplnm(NXtmon), DAy, NDays)
            AKpln = dayval(AKplnm(MOn), AKplnm(NXtmon), DAy, NDays)
         ELSE IF ((NUptfg == 2) .OR. (NUptfg == -2)) THEN
            !           half-saturation kinetics for plant uptake and immobilization
            SKsatn(1) = dayval(SKunim(MOn), SKunim(NXtmon), DAy, NDays)
            SKsatn(2) = dayval(SKuamm(MOn), SKuamm(NXtmon), DAy, NDays)
            SKsatn(3) = dayval(SKinim(MOn), SKinim(NXtmon), DAy, NDays)
            SKsatn(4) = dayval(SKiamm(MOn), SKiamm(NXtmon), DAy, NDays)
            UKsatn(1) = dayval(UKunim(MOn), UKunim(NXtmon), DAy, NDays)
            UKsatn(2) = dayval(UKuamm(MOn), UKuamm(NXtmon), DAy, NDays)
            UKsatn(3) = dayval(UKinim(MOn), UKinim(NXtmon), DAy, NDays)
            UKsatn(4) = dayval(UKiamm(MOn), UKiamm(NXtmon), DAy, NDays)
            LKsatn(1) = dayval(LKunim(MOn), LKunim(NXtmon), DAy, NDays)
            LKsatn(2) = dayval(LKuamm(MOn), LKuamm(NXtmon), DAy, NDays)
            LKsatn(3) = dayval(LKinim(MOn), LKinim(NXtmon), DAy, NDays)
            LKsatn(4) = dayval(LKiamm(MOn), LKiamm(NXtmon), DAy, NDays)
            AKsatn(1) = dayval(AKunim(MOn), AKunim(NXtmon), DAy, NDays)
            AKsatn(2) = dayval(AKuamm(MOn), AKuamm(NXtmon), DAy, NDays)
            AKsatn(3) = dayval(AKinim(MOn), AKinim(NXtmon), DAy, NDays)
            AKsatn(4) = dayval(AKiamm(MOn), AKiamm(NXtmon), DAy, NDays)
         END IF
         !         plant uptake parmameters for nitrogen do not vary
      END IF

      IF (NUptfg == 1) THEN
         !         yield-based plant uptake parameters vary monthly, and
         !         daily targets must be calculated from a trapezoidal
         !         function

         !           get initial values of previous month's final daily uptake target
         IF (STfg == 1) CALL yupini(DElt60, YR, MOn, DAy, NDay, NCrp, CRpdat, CRpday, CRpfrc, &
               & NUptgt, NUptfm, SNuptm, UNuptm, LNuptm, ANuptm, SPnutg, &
               & UPnutg, LPnutg, APnutg)
         CALL yuptgt(DElt60, YR, MOn, DAy, NDays, NCrp, CRpdat, CRpday, CRpfrc, NUptgt, NUptfm, &
               & SNuptm, UNuptm, LNuptm, ANuptm, SPnutg, UPnutg, LPnutg, APnutg, SNdfc, UNdfc, &
               & LNdfc, ANdfc, TNdfc, SNuptg, UNuptg, LNuptg, ANuptg)

      END IF
   END IF

   IF (ALpnfg == 1) THEN
      !       calculate above-ground and litter compartment plant returns

      IF (brxnfg == 1) THEN
         !         recalculate reaction fluxes
         REtagn = KRetan(1) * AGpltn
         RTlln(1) = KRetan(2) * LIttrn * (1.0 - KRetan(4))
         RTlln(2) = KRetan(3) * LIttrn * (1.0 - KRetan(4))
         RTrln(1) = KRetan(2) * LIttrn * KRetan(4)
         RTrln(2) = KRetan(3) * LIttrn * KRetan(4)
         RTlln(3) = RTlln(1) + RTlln(2)
         RTrln(3) = RTrln(1) + RTrln(2)
      END IF
      retln = RTlln(3) + RTrln(3)

      !       update above-ground storage
      IF (REtagn > AGpltn) THEN
         !         reduce plant return to make storage non-negative
         REtagn = AGpltn
         AGpltn = 0.0
      ELSE
         !         use calculated flux
         AGpltn = AGpltn - REtagn
      END IF

      !       update litter storage
      IF (retln > LIttrn) THEN
         !         reduce plant returns to make storage non-negative
         RTlln(1) = RTlln(1) * LIttrn / retln
         RTlln(2) = RTlln(2) * LIttrn / retln
         RTrln(1) = RTrln(1) * LIttrn / retln
         RTrln(2) = RTrln(2) * LIttrn / retln
         RTlln(3) = RTlln(1) + RTlln(2)
         RTrln(3) = RTrln(1) + RTrln(2)
         retln = LIttrn
         LIttrn = 0.0
      ELSE
         !         use calculated flux
         LIttrn = LIttrn - retln
      END IF

      !       update target storages
      LIttrn = LIttrn + REtagn
      SN(1) = SN(1) + RTlln(1)
      SN(7) = SN(7) + RTrln(1)
      UN(1) = UN(1) + RTlln(2)
      UN(7) = UN(7) + RTrln(2)
   ELSE
      !       no above-ground compartments - zero fluxes
      REtagn = 0.0
      RTlln(1) = 0.0
      RTlln(2) = 0.0
      RTlln(3) = 0.0
      RTrln(1) = 0.0
      RTrln(2) = 0.0
      RTrln(3) = 0.0
   END IF

   !     update storages for atmospheric deposition and lateral inflow
   SN(1) = SN(1) + LIsedn(1) + NIadep(3, 1)
   SN(2) = SN(2) + LIsedn(2)
   SN(3) = SN(3) + LIams(1) + NIadep(2, 1)
   SN(4) = SN(4) + LIno3(1) + NIadep(1, 1)
   SN(6) = SN(6) + LIsln(1)
   SN(7) = SN(7) + LIsedn(3)
   SN(8) = SN(8) + LIsrn(1)
   UN(1) = UN(1) + NIadep(3, 2)
   UN(3) = UN(3) + LIams(2) + NIadep(2, 2)
   UN(4) = UN(4) + LIno3(2) + NIadep(1, 2)
   UN(6) = UN(6) + LIsln(2)
   UN(8) = UN(8) + LIsrn(2)
   IN(1) = IN(1) + LIams(3)
   IN(2) = IN(2) + LIno3(3)
   IN(3) = IN(3) + LIsln(3)
   IN(4) = IN(4) + LIsrn(3)

   IF (SOsed > 0.0) THEN
      !       there is sediment/soil being eroded from the land surface

      !       determine the fraction of nitrogen in the
      !       surface layer storage being removed on/with sediment
      CALL sdfrac(SOsed, SLme, LSno, DAtim, MEssu, MSgfl, PSwcnt(1), PSwcnt(2), fsd)

      !       transport particulate labile organic nitrogen with/on sediment
      CALL sedmov(fsd, SN(1), SEdn(1))

      !       transport adsorbed ammonium with/on sediment
      CALL sedmov(fsd, SN(2), SEdn(2))

      !       transport particulate refractory organic nitrogen with/on sediment
      CALL sedmov(fsd, SN(7), SEdn(3))
   ELSE
      !       there is no sediment/soil being eroded from the land
      !       surface so zero fluxes
      SEdn(1) = 0.0
      SEdn(2) = 0.0
      SEdn(3) = 0.0
   END IF

   !     move solution ammonium with water in the topsoil layers
   CALL topmov(FRac, SN(3), UN(3), IN(1), TSams)

   !     move solution nitrate with water in the topsoil layers
   CALL topmov(FRac, SN(4), UN(4), IN(2), TSno3)

   !     move solution labile organic n with water in the topsoil layers
   CALL topmov(FRac, SN(6), UN(6), IN(3), TSsln)

   !     move solution refractory organic n with water in the topsoil layers
   CALL topmov(FRac, SN(8), UN(8), IN(4), TSsrn)

   !     perform reactions on nitrogen in the surface layer storage
   CALL nitrxn(LSno, MSgfl, DAtim, MEssu, ITmaxa, GNpm, brxnfg, crxnfg, FOrafg, SLtmp, MSt(1), &
         & SLsm, SNpm, layid(1), SKpln, NUptfg, FIxnfg, ALpnfg, AMvofg, SNuptg, NMxrat, &
         & WIltpt(1), SOrnpm, SKvol, THvol, TRfvol, SKsatn, SCsatn, KRetbn(1), KRetbn(5), &
         & ANutf(1), SUrs, SNdfc, NWcnt, NEcnt, AGpltn, SN, SNrxf)

   !     perform reactions on nitrogen in the upper layer
   !     principal storage
   CALL nitrxn(LSno, MSgfl, DAtim, MEssu, ITmaxa, GNpm, brxnfg, crxnfg, FOrafg, ULtmp, MSt(2), &
         & ULsm, UNpm, layid(2), UKpln, NUptfg, FIxnfg, ALpnfg, AMvofg, UNuptg, NMxrat, &
         & WIltpt(2), UOrnpm, UKvol, THvol, TRfvol, UKsatn, UCsatn, KRetbn(2), KRetbn(5), &
         & ANutf(2), UZs, UNdfc, NWcnt, NEcnt, AGpltn, UN, UNrxf)

   !     add lateral inflows
   LN(3) = LN(3) + LIams(4)
   LN(4) = LN(4) + LIno3(4)
   LN(6) = LN(6) + LIsln(4)
   LN(8) = LN(8) + LIsrn(4)
   AN(3) = AN(3) + LIams(5)
   AN(4) = AN(4) + LIno3(5)
   AN(6) = AN(6) + LIsln(5)
   AN(8) = AN(8) + LIsrn(5)

   !     transport solution ammonium in the subsurface layers
   CALL submov(TSams(3), FRac(6), FRac(7), FRac(8), LN(3), AN(3), SSams)

   !     transport solution nitrate in the subsurface layers
   CALL submov(TSno3(3), FRac(6), FRac(7), FRac(8), LN(4), AN(4), SSno3)

   !     transport solution labile organic nitrogen in the subsurface layers
   CALL submov(TSsln(3), FRac(6), FRac(7), FRac(8), LN(6), AN(6), SSsln)

   !     transport solution refractory organic nitrogen in the subsurface layers
   CALL submov(TSsrn(3), FRac(6), FRac(7), FRac(8), LN(8), AN(8), SSsrn)

   !     perform reactions on nitrogen in the lower layer storage
   CALL nitrxn(LSno, MSgfl, DAtim, MEssu, ITmaxa, GNpm, brxnfg, crxnfg, FOrafg, LGtmp, MSt(4), &
         & LLsm, LNpm, layid(3), LKpln, NUptfg, FIxnfg, ALpnfg, AMvofg, LNuptg, NMxrat, &
         & WIltpt(3), LOrnpm, LKvol, THvol, TRfvol, LKsatn, LCsatn, KRetbn(3), KRetbn(5), &
         & ANutf(3), LZs, LNdfc, NWcnt, NEcnt, AGpltn, LN, LNrxf)

   !     perform reactions on nitrogen in the active
   !     groundwater storage
   !     the calculation of mst(5) in section mstlay results in a
   !     non-zero value when frac(8)=1.0.  this causes adsorption
   !     calculations by sv to compute a negative nh3 storage;
   !     moistm is a dummy soil moisture which is set to 0.0 if
   !     frac(8)= 1.0.
   moistm = MSt(5)
   IF (FRac(8) >= 1.0) moistm = 0.0

   CALL nitrxn(LSno, MSgfl, DAtim, MEssu, ITmaxa, GNpm, brxnfg, crxnfg, FOrafg, LGtmp, moistm, &
         & ALsm, ANpm, layid(4), AKpln, NUptfg, FIxnfg, ALpnfg, AMvofg, ANuptg, NMxrat, &
         & WIltpt(4), AOrnpm, AKvol, THvol, TRfvol, AKsatn, ACsatn, KRetbn(4), KRetbn(5), &
         & ANutf(4), AGws, ANdfc, NWcnt, NEcnt, AGpltn, AN, ANrxf)

   !     find total nitrogen outflows due to overland flow erosion
   SOsedn = SEdn(1) + SEdn(2) + SEdn(3)

   !     find total outflows from the pervious land segment
   POno3 = TSno3(1) + TSno3(5) + SSno3(3)
   POnh4 = TSams(1) + TSams(5) + SSams(3) + SEdn(2)
   POorn = TSsln(1) + TSsln(5) + SSsln(3) + SEdn(1) + TSsrn(1) + TSsrn(5) + SSsrn(3) + SEdn(3)
   POnitr = POno3 + POnh4 + POorn

   !     store reaction fluxes for printout
   ORnmn(1) = SNrxf(3)
   AMimb(1) = SNrxf(4)
   AMupb(1) = SNrxf(5)
   NIimb(1) = SNrxf(6)
   NIupb(1) = SNrxf(7)
   AMnit(1) = SNrxf(8)
   DEnif(1) = SNrxf(9)
   AMvol(1) = SNrxf(10)
   REfron(1) = SNrxf(11)
   RTlbn(1) = SNrxf(12)
   RTrbn(1) = SNrxf(13)
   AMupa(1) = SNrxf(14)
   NIupa(1) = SNrxf(15)
   NFixfx(1) = SNrxf(16)
   ORnmn(2) = UNrxf(3)
   AMimb(2) = UNrxf(4)
   AMupb(2) = UNrxf(5)
   NIimb(2) = UNrxf(6)
   NIupb(2) = UNrxf(7)
   AMnit(2) = UNrxf(8)
   DEnif(2) = UNrxf(9)
   AMvol(2) = UNrxf(10)
   REfron(2) = UNrxf(11)
   RTlbn(2) = UNrxf(12)
   RTrbn(2) = UNrxf(13)
   AMupa(2) = UNrxf(14)
   NIupa(2) = UNrxf(15)
   NFixfx(2) = UNrxf(16)
   ORnmn(3) = LNrxf(3)
   AMimb(3) = LNrxf(4)
   AMupb(3) = LNrxf(5)
   NIimb(3) = LNrxf(6)
   NIupb(3) = LNrxf(7)
   AMnit(3) = LNrxf(8)
   DEnif(3) = LNrxf(9)
   AMvol(3) = LNrxf(10)
   REfron(3) = LNrxf(11)
   RTlbn(3) = LNrxf(12)
   RTrbn(3) = LNrxf(13)
   AMupa(3) = LNrxf(14)
   NIupa(3) = LNrxf(15)
   NFixfx(3) = LNrxf(16)
   ORnmn(4) = ANrxf(3)
   AMimb(4) = ANrxf(4)
   AMupb(4) = ANrxf(5)
   NIimb(4) = ANrxf(6)
   NIupb(4) = ANrxf(7)
   AMnit(4) = ANrxf(8)
   DEnif(4) = ANrxf(9)
   AMvol(4) = ANrxf(10)
   REfron(4) = ANrxf(11)
   RTlbn(4) = ANrxf(12)
   RTrbn(4) = ANrxf(13)
   AMupa(4) = ANrxf(14)
   NIupa(4) = ANrxf(15)
   NFixfx(4) = ANrxf(16)
   ORnmn(5) = ORnmn(1) + ORnmn(2) + ORnmn(3) + ORnmn(4)
   AMimb(5) = AMimb(1) + AMimb(2) + AMimb(3) + AMimb(4)
   AMupb(5) = AMupb(1) + AMupb(2) + AMupb(3) + AMupb(4)
   NIimb(5) = NIimb(1) + NIimb(2) + NIimb(3) + NIimb(4)
   NIupb(5) = NIupb(1) + NIupb(2) + NIupb(3) + NIupb(4)
   AMnit(5) = AMnit(1) + AMnit(2) + AMnit(3) + AMnit(4)
   DEnif(5) = DEnif(1) + DEnif(2) + DEnif(3) + DEnif(4)
   AMvol(5) = AMvol(1) + AMvol(2) + AMvol(3) + AMvol(4)
   REfron(5) = REfron(1) + REfron(2) + REfron(3) + REfron(4)
   RTlbn(5) = RTlbn(1) + RTlbn(2) + RTlbn(3) + RTlbn(4)
   RTrbn(5) = RTrbn(1) + RTrbn(2) + RTrbn(3) + RTrbn(4)
   AMupa(5) = AMupa(1) + AMupa(2) + AMupa(3) + AMupa(4)
   NIupa(5) = NIupa(1) + NIupa(2) + NIupa(3) + NIupa(4)
   NFixfx(5) = NFixfx(1) + NFixfx(2) + NFixfx(3) + NFixfx(4)

   !     find the totals of nitrogen in soil storage
   TN(1) = SN(1) + UN(1) + LN(1) + AN(1)
   TN(2) = SN(2) + UN(2) + LN(2) + AN(2)
   TN(3) = SN(3) + UN(3) + IN(1) + LN(3) + AN(3)
   TN(4) = SN(4) + UN(4) + IN(2) + LN(4) + AN(4)
   TN(6) = SN(6) + UN(6) + IN(3) + LN(6) + AN(6)
   TN(7) = SN(7) + UN(7) + LN(7) + AN(7)
   TN(8) = SN(8) + UN(8) + IN(4) + LN(8) + AN(8)

   !     find the total nitrogen in plant storage
   TN(5) = SN(5) + UN(5) + LN(5) + AN(5)
   !       above-ground compartments being simulated
   IF (ALpnfg == 1) TN(5) = TN(5) + AGpltn + LIttrn

   !       find the total N uptake deficit
   IF (NUptfg == 1) TNdfc = SNdfc + UNdfc + LNdfc + ANdfc

   !     total nitrogen in storage
   TNit(1) = SN(1) + SN(2) + SN(3) + SN(4) + SN(5) + SN(6) + SN(7) + SN(8)
   TNit(2) = UN(1) + UN(2) + UN(3) + UN(4) + UN(5) + UN(6) + UN(7) + UN(8)
   TNit(3) = IN(1) + IN(2) + IN(3) + IN(4)
   TNit(4) = LN(1) + LN(2) + LN(3) + LN(4) + LN(5) + LN(6) + LN(7) + LN(8)
   TNit(5) = AN(1) + AN(2) + AN(3) + AN(4) + AN(5) + AN(6) + AN(7) + AN(8)
   TOtnit = TN(1) + TN(2) + TN(3) + TN(4) + TN(5) + TN(6) + TN(7) + TN(8)

END SUBROUTINE nitr


SUBROUTINE nitacc(Frmrow, Torow)
   USE hspf_scratch_cplni, ONLY: &
         in, &
         ncfx1, &
         ncfx10, &
         ncfx11, &
         ncfx12, &
         ncfx13, &
         ncfx14, &
         ncfx15, &
         ncfx16, &
         ncfx17, &
         ncfx18, &
         ncfx19, &
         ncfx2, &
         ncfx20, &
         ncfx21, &
         ncfx22, &
         ncfx23, &
         ncfx24, &
         ncfx25, &
         ncfx26, &
         ncfx27, &
         ncfx28, &
         ncfx3, &
         ncfx4, &
         ncfx5, &
         ncfx6, &
         ncfx7, &
         ncfx8, &
         ncfx9, &
         nitif, &
         nitlif, &
         nsdif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section nitr

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NITR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i3, i4, i5, j
   REAL :: r0

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec, setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i3 = 3
   i4 = 4
   i5 = 5
   r0 = 0.0

   CALL accvec(i4, NItif(1, Frmrow), NItif(1, Torow))
   !       reset current value of special-action accumulators
   IF (Torow == 3) CALL setvec(i4, r0, NItif(1, 1))

   DO i = 1, 4
      CALL accvec(i5, NItlif(1, i, Frmrow), NItlif(1, i, Torow))
   END DO

   CALL accvec(i3, NSdif(1, Frmrow), NSdif(1, Torow))

   CALL accvec(i3, NCfx1(1, Frmrow), NCfx1(1, Torow))

   CALL accvec(i5, NCfx2(1, Frmrow), NCfx2(1, Torow))

   CALL accvec(i3, NCfx3(1, Frmrow), NCfx3(1, Torow))

   CALL accvec(i5, NCfx4(1, Frmrow), NCfx4(1, Torow))

   CALL accvec(i3, NCfx5(1, Frmrow), NCfx5(1, Torow))

   CALL accvec(i5, NCfx6(1, Frmrow), NCfx6(1, Torow))

   CALL accvec(i5, NCfx7(1, Frmrow), NCfx7(1, Torow))

   CALL accvec(i5, NCfx8(1, Frmrow), NCfx8(1, Torow))

   CALL accvec(i5, NCfx9(1, Frmrow), NCfx9(1, Torow))

   DO j = 1, 3
      DO i = 1, 2
         NCfx10(j, i, Torow) = NCfx10(j, i, Torow) + NCfx10(j, i, Frmrow)
         NCfx11(j, i, Torow) = NCfx11(j, i, Torow) + NCfx11(j, i, Frmrow)
      END DO
   END DO

   CALL accvec(i5, NCfx12(1, Frmrow), NCfx12(1, Torow))

   CALL accvec(i5, NCfx13(1, Frmrow), NCfx13(1, Torow))

   CALL accvec(i3, NCfx14(1, Frmrow), NCfx14(1, Torow))

   CALL accvec(i5, NCfx15(1, Frmrow), NCfx15(1, Torow))

   CALL accvec(i3, NCfx16(1, Frmrow), NCfx16(1, Torow))

   CALL accvec(i5, NCfx17(1, Frmrow), NCfx17(1, Torow))

   CALL accvec(i5, NCfx18(1, Frmrow), NCfx18(1, Torow))

   CALL accvec(i5, NCfx19(1, Frmrow), NCfx19(1, Torow))

   CALL accvec(i5, NCfx20(1, Frmrow), NCfx20(1, Torow))

   CALL accvec(i5, NCfx21(1, Frmrow), NCfx21(1, Torow))

   CALL accvec(i5, NCfx22(1, Frmrow), NCfx22(1, Torow))

   CALL accvec(i5, NCfx23(1, Frmrow), NCfx23(1, Torow))

   CALL accvec(i1, NCfx24(1, Frmrow), NCfx24(1, Torow))

   CALL accvec(i3, NCfx25(1, Frmrow), NCfx25(1, Torow))

   CALL accvec(i3, NCfx26(1, Frmrow), NCfx26(1, Torow))

   CALL accvec(i5, NCfx27(1, Frmrow), NCfx27(1, Torow))

   CALL accvec(i5, NCfx28(1, Frmrow), NCfx28(1, Torow))

END SUBROUTINE nitacc


SUBROUTINE nitprt(Lev, Printu, Agmaid, Mfacta, Mfactb, Unitfg, Binu)
   USE hspf_scratch_cplni, ONLY: &
         agpltn, &
         alpnfg, &
         amvofg, &
         an, &
         bflag, &
         datim, &
         fixnfg, &
         in, &
         liamsx, &
         lino3x, &
         lisdnx, &
         lislnx, &
         lisrnx, &
         littrn, &
         ln, &
         lsno, &
         messu, &
         msgfl, &
         ncfx1, &
         ncfx10, &
         ncfx11, &
         ncfx12, &
         ncfx13, &
         ncfx14, &
         ncfx15, &
         ncfx16, &
         ncfx17, &
         ncfx18, &
         ncfx19, &
         ncfx2, &
         ncfx20, &
         ncfx21, &
         ncfx22, &
         ncfx23, &
         ncfx24, &
         ncfx25, &
         ncfx26, &
         ncfx27, &
         ncfx28, &
         ncfx3, &
         ncfx4, &
         ncfx5, &
         ncfx6, &
         ncfx7, &
         ncfx8, &
         ncfx9, &
         ndfct, &
         niadfg, &
         nitif, &
         nitlif, &
         nsdif, &
         nuptfg, &
         nwcnt, &
         pflag, &
         sn, &
         tn, &
         totn, &
         un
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
   INTEGER, INTENT(IN) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     AGMAID - ???
   !     MFACTA - ???
   !     MFACTB - ???
   !     UNITFG - ???
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NITR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, adfg, i, i0, i1, i3, i4, i5, i8, j, latfg, n
   REAL, DIMENSION(231) :: aprint
   CHARACTER(32), DIMENSION(3, 2) :: cadtot, ccfl10, ccfl11
   CHARACTER(32), DIMENSION(5) :: ccfl12, ccfl17, ccfl18, ccfl19, ccfl20, ccfl21, ccfl22, ccfl23, &
         & ccfl27, ccfl28, ccflx2, ccflx6, ccflx7, ccflx8, ccflx9, cdefct, &
         & clatins, clifx1
   CHARACTER(32), DIMENSION(3) :: ccfl25, ccfl26, ccflx3
   CHARACTER(256), DIMENSION(231) :: chead
   INTEGER, DIMENSION(231) :: clen
   CHARACTER(32), DIMENSION(8) :: cstat
   INTEGER, DIMENSION(5) :: exdat
   REAL :: matdif, matin, nstor, nstors, padall, pponh4, pponit, ppono3, ppoorn, psosd, r0, total
   REAL, DIMENSION(3, 2) :: padtot, pcfl10, pcfl11
   REAL, DIMENSION(5) :: pcfl12, pcfl13, pcfl15, pcfl17, pcfl18, pcfl19, pcfl20, pcfl21, pcfl22, &
         & pcfl23, pcfl27, pcfl28, pcflx2, pcflx4, pcflx6, pcflx7, pcflx8, pcflx9, &
         & pdefct, plitot
   REAL, DIMENSION(3) :: pcfl14, pcfl16, pcfl25, pcfl26, pcflx1, pcflx3, pcflx5
   REAL, DIMENSION(1) :: pcfl24, pstata, rval
   REAL, DIMENSION(4) :: piflx, plifx2, pstati
   REAL, DIMENSION(5, 5) :: plifx1
   REAL, DIMENSION(8) :: pstat
   CHARACTER(32) :: unitid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL balchk, binhed, binrec, exdate, trnvec, zipr

   !     + + + HISTORY + + +
   !     03/27/2007  PBD enhanced binary output headers, fixed applications so
   !                 that data is always written if header has been written

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i4 = 4
   i5 = 5
   i8 = 8
   r0 = 0.0

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat(1) = "ADS LABIL ORGANIC N"
   cstat(2) = "NH4-N ADS"
   cstat(3) = "NH4-N SOL"
   cstat(4) = "NO3/2-N"
   cstat(5) = "PLANT N"
   cstat(6) = "SOL LABIL ORGANIC N"
   cstat(7) = "ADS REFR ORGANIC N"
   cstat(8) = "SOL REFR ORGANIC N"
   cdefct(1) = "SURFACE SNDFC"
   cdefct(2) = "UPPER PRIN UNDFC"
   cdefct(3) = "LOWER LNDFC"
   cdefct(4) = "ACTIVE GW ANDFC"
   cdefct(5) = "TOTAL TNDFC"
   ccfl10(1, 1) = "NO3-N - SURFACE LAYER - DRY AD"
   ccfl10(1, 2) = "NO3-N - UPPER LAYER - DRY AD"
   ccfl10(2, 1) = "NH4-N - SURFACE LAYER - DRY AD"
   ccfl10(2, 2) = "NH4-N - UPPER LAYER - DRY AD"
   ccfl10(3, 1) = "ORGN - SURFACE LAYER - DRY AD"
   ccfl10(3, 2) = "ORGN - UPPER LAYER - DRY AD"
   ccfl11(1, 1) = "NO3-N - SURFACE LAYER - WET AD"
   ccfl11(1, 2) = "NO3-N - UPPER LAYER - WET AD"
   ccfl11(2, 1) = "NH4-N - SURFACE LAYER - WET AD"
   ccfl11(2, 2) = "NH4-N - UPPER LAYER - WET AD"
   ccfl11(3, 1) = "ORGN - SURFACE LAYER - WET AD"
   ccfl11(3, 2) = "ORGN - UPPER LAYER - WET AD"
   cadtot(1, 1) = "NO3-N - SURFACE LAYER - TOTAL AD"
   cadtot(1, 2) = "NO3-N - UPPER LAYER - TOTAL AD"
   cadtot(2, 1) = "NH4-N - SURFACE LAYER - TOTAL AD"
   cadtot(2, 2) = "NH4-N - UPPER LAYER - TOTAL AD"
   cadtot(3, 1) = "ORGN - SURFACE LAYER - TOTAL AD"
   cadtot(3, 2) = "ORGN - UPPER LAYER - TOTAL AD"
   clifx1(1) = "SURFACE"
   clifx1(2) = "UPPER"
   clifx1(3) = "INTERFLOW"
   clifx1(4) = "LOWER"
   clifx1(5) = "ACTIVE GW"
   clatins(1) = "NH4-N"
   clatins(2) = "NO3+NO2-N"
   clatins(3) = "LABILE ORGN"
   clatins(4) = "REFRAC ORGN"
   clatins(5) = "TOTALS"
   ccflx2(1) = " - SURFACE LAYER OUTFLOW"
   ccflx2(2) = " - SURFACE LAYER PERC"
   ccflx2(3) = " - UPPER LAYER PERC"
   ccflx2(4) = " - UPPER LAYER TO TRANS"
   ccflx2(5) = " - UPPER LAYER OUTFLOW"
   ccflx3(1) = " - LOWER LAYER PERC"
   ccflx3(2) = " - LOWER LAYER DEEP PERC"
   ccflx3(3) = " - GROUNDWATER OUTFLOW"
   ccfl25(1) = "SRTLLN"
   ccfl25(2) = "URTLLN"
   ccfl25(3) = "TRTLLN"
   ccfl26(1) = "SRTRLN"
   ccfl26(2) = "URTRLN"
   ccfl26(3) = "TRTRLN"
   ccfl27(1) = "SRTLBN"
   ccfl27(2) = "URTLBN"
   ccfl27(3) = "LRTLBN"
   ccfl27(4) = "ARTLBN"
   ccfl27(5) = "TRTLBN"
   ccfl28(1) = "SRTRBN"
   ccfl28(2) = "URTRBN"
   ccfl28(3) = "LRTRBN"
   ccfl28(4) = "ARTRBN"
   ccfl28(5) = "TRTRBN"
   ccfl21(1) = "SAMUPA"
   ccfl21(2) = "UAMUPA"
   ccfl21(3) = "LAMUPA"
   ccfl21(4) = "AAMUPA"
   ccfl21(5) = "TAMUPA"
   ccfl23(1) = "SAMUPB"
   ccfl23(2) = "UAMUPB"
   ccfl23(3) = "LAMUPB"
   ccfl23(4) = "AAMUPB"
   ccfl23(5) = "TAMUPB"
   ccfl20(1) = "SNIUPA"
   ccfl20(2) = "UNIUPA"
   ccfl20(3) = "LNIUPA"
   ccfl20(4) = "ANIUPA"
   ccfl20(5) = "TNIUPA"
   ccfl22(1) = "SNIUPB"
   ccfl22(2) = "UNIUPB"
   ccfl22(3) = "LNIUPB"
   ccfl22(4) = "ANIUPB"
   ccfl22(5) = "TNIUPB"
   ccflx6(1) = "SDENI"
   ccflx6(2) = "UDENI"
   ccflx6(3) = "LDENI"
   ccflx6(4) = "ADENI"
   ccflx6(5) = "TDENI"
   ccflx7(1) = "SAMNIT"
   ccflx7(2) = "UAMNIT"
   ccflx7(3) = "LAMNIT"
   ccflx7(4) = "AAMNIT"
   ccflx7(5) = "TAMNIT"
   ccflx8(1) = "SAMIMB"
   ccflx8(2) = "UAMIMB"
   ccflx8(3) = "LAMIMB"
   ccflx8(4) = "AAMIMB"
   ccflx8(5) = "TAMIMB"
   ccflx9(1) = "SORNMN"
   ccflx9(2) = "UORNMN"
   ccflx9(3) = "LORNMN"
   ccflx9(4) = "AORNMN"
   ccflx9(5) = "TORNMN"
   ccfl17(1) = "SNIIMB"
   ccfl17(2) = "UNIIMB"
   ccfl17(3) = "LNIIMB"
   ccfl17(4) = "ANIIMB"
   ccfl17(5) = "TNIIMB"
   ccfl19(1) = "SREFON"
   ccfl19(2) = "UREFON"
   ccfl19(3) = "LREFON"
   ccfl19(4) = "AREFON"
   ccfl19(5) = "TREFON"
   ccfl12(1) = "SFIXN"
   ccfl12(2) = "UFIXN"
   ccfl12(3) = "LFIXN"
   ccfl12(4) = "AFIXN"
   ccfl12(5) = "TFIXN"
   ccfl18(1) = "SAMVOL"
   ccfl18(2) = "UAMVOL"
   ccfl18(3) = "LAMVOL"
   ccfl18(4) = "AAMVOL"
   ccfl18(5) = "TAMVOL"

   !     print section header
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** NITR ***")

      !       state variables

      !       print heading
      WRITE(Printu, 99002) Agmaid
      99002 FORMAT(/, "   STATE VARIABLES   ", a8)
      WRITE(Printu, 99003)
      99003 FORMAT(/, 5X, "STORAGES BY LAYER", 40X, "SOL LABIL ADS LABIL  SOL", &
            " REFR  ADS REFR")
      WRITE(Printu, 99004)
      99004 FORMAT(31X, " NH4-N SOL NH4-N ADS   NO3/2-N ORGANIC N", &
            &" ORGANIC N ORGANIC N ORGANIC N   PLANT N", 13X, "TOTAL N")
   END IF

   IF (ALpnfg == 1) THEN
      !       above-ground and litter compartments simulated

      !       above-ground layer
      rval(1) = AGpltn
      CALL trnvec(i1, rval, Mfacta, Mfactb, pstata)
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99005) pstata
         99005 FORMAT(/, 7X, "ABOVE-GROUND PLANT", 77X, 2F10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         !         compile values for binary printout
         acnt = acnt + 1
         aprint(acnt) = pstata(1)
         chead(acnt) = "ABOVE-GROUND PLANT STORAGE"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      !       litter layer
      rval(1) = LIttrn
      CALL trnvec(i1, rval, Mfacta, Mfactb, pstata)
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99006) pstata
         99006 FORMAT(7X, "LITTER", 89X, 2F10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pstata(1)
         chead(acnt) = "LITTER STORAGE"
         clen(acnt) = len_trim(chead(acnt))
      END IF
   END IF

   !     surface layer
   CALL trnvec(i8, SN, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4) + pstat(5) + pstat(6) + pstat(7) + pstat(8)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99007) pstat(3), pstat(2), pstat(4), pstat(6), pstat(1), pstat(8), pstat(7), &
            & pstat(5), total
      99007 FORMAT(/, 7X, "SURFACE LAYER", 11X, 8F10.3, 10X, f10.3)
   END IF

   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = pstat(3)
      chead(acnt) = trim(cstat(3)) // " - SURFACE LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(2)
      chead(acnt) = trim(cstat(2)) // " - SURFACE LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(4)
      chead(acnt) = trim(cstat(4)) // " - SURFACE LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(6)
      chead(acnt) = trim(cstat(6)) // " - SURFACE LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(1)
      chead(acnt) = trim(cstat(1)) // " - SURFACE LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(8)
      chead(acnt) = trim(cstat(8)) // " - SURFACE LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(7)
      chead(acnt) = trim(cstat(7)) // " - SURFACE LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(5)
      chead(acnt) = trim(cstat(5)) // " - SURFACE LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL N - SURFACE LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   !     upper layer
   CALL trnvec(i8, UN, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4) + pstat(5) + pstat(6) + pstat(7) + pstat(8)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99008) pstat(3), pstat(2), pstat(4), pstat(6), pstat(1), pstat(8), pstat(7), &
            & pstat(5), total
      99008 FORMAT(7X, "UPPER PRINCIPAL", 9X, 8F10.3, 10X, f10.3)
   END IF

   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = pstat(3)
      chead(acnt) = trim(cstat(3)) // " - UPPER PRINCIPAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(2)
      chead(acnt) = trim(cstat(2)) // " - UPPER PRINCIPAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(4)
      chead(acnt) = trim(cstat(4)) // " - UPPER PRINCIPAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(6)
      chead(acnt) = trim(cstat(6)) // " - UPPER PRINCIPAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(1)
      chead(acnt) = trim(cstat(1)) // " - UPPER PRINCIPAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(8)
      chead(acnt) = trim(cstat(8)) // " - UPPER PRINCIPAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(7)
      chead(acnt) = trim(cstat(7)) // " - UPPER PRINCIPAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(5)
      chead(acnt) = trim(cstat(5)) // " - UPPER PRINCIPAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL N - UPPER PRINCIPAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   !     interflow layer
   CALL trnvec(i4, IN, Mfacta, Mfactb, pstati)
   total = pstati(1) + pstati(2) + pstati(3) + pstati(4)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99009) pstati, total
      99009 FORMAT(7X, "UPPER TRANSITORY(INTER) ", f10.3, 10X, 2F10.3, 10X, f10.3, 30X, f10.3)
   END IF

   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = pstati(1)
      chead(acnt) = trim(cstat(3)) // " - UPPER TRANSITORY STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstati(2)
      chead(acnt) = trim(cstat(4)) // " - UPPER TRANSITORY STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstati(3)
      chead(acnt) = trim(cstat(6)) // " - UPPER TRANSITORY STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstati(4)
      chead(acnt) = trim(cstat(8)) // " - UPPER TRANSITORY STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL N - UPPER TRANSITORY STORAGE"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   !     lower layer
   CALL trnvec(i8, LN, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4) + pstat(5) + pstat(6) + pstat(7) + pstat(8)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99010) pstat(3), pstat(2), pstat(4), pstat(6), pstat(1), pstat(8), pstat(7), &
            & pstat(5), total
      99010 FORMAT(7X, "LOWER LAYER", 13X, 8F10.3, 10X, f10.3)
   END IF

   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = pstat(3)
      chead(acnt) = trim(cstat(3)) // " - LOWER LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(2)
      chead(acnt) = trim(cstat(2)) // " - LOWER LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(4)
      chead(acnt) = trim(cstat(4)) // " - LOWER LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(6)
      chead(acnt) = trim(cstat(6)) // " - LOWER LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(1)
      chead(acnt) = trim(cstat(1)) // " - LOWER LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(8)
      chead(acnt) = trim(cstat(8)) // " - LOWER LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(7)
      chead(acnt) = trim(cstat(7)) // " - LOWER LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(5)
      chead(acnt) = trim(cstat(5)) // " - LOWER LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL N - LOWER LAYER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   !     groundwater layer
   CALL trnvec(i8, AN, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4) + pstat(5) + pstat(6) + pstat(7) + pstat(8)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99011) pstat(3), pstat(2), pstat(4), pstat(6), pstat(1), pstat(8), pstat(7), &
            & pstat(5), total
      99011 FORMAT(7X, "ACTIVE GROUNDWATER", 6X, 8F10.3, 10X, f10.3)
   END IF

   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = pstat(3)
      chead(acnt) = trim(cstat(3)) // " - ACTIVE GROUNDWATER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(2)
      chead(acnt) = trim(cstat(2)) // " - ACTIVE GROUNDWATER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(4)
      chead(acnt) = trim(cstat(4)) // " - ACTIVE GROUNDWATER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(6)
      chead(acnt) = trim(cstat(6)) // " - ACTIVE GROUNDWATER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(1)
      chead(acnt) = trim(cstat(1)) // " - ACTIVE GROUNDWATER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(8)
      chead(acnt) = trim(cstat(8)) // " - ACTIVE GROUNDWATER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(7)
      chead(acnt) = trim(cstat(7)) // " - ACTIVE GROUNDWATER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(5)
      chead(acnt) = trim(cstat(5)) // " - ACTIVE GROUNDWATER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL N - ACTIVE GROUNDWATER STORAGE"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   !     total of all layers
   CALL trnvec(i8, TN, Mfacta, Mfactb, pstat)
   total = pstat(1) + pstat(2) + pstat(3) + pstat(4) + pstat(5) + pstat(6) + pstat(7) + pstat(8)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99012) pstat(3), pstat(2), pstat(4), pstat(6), pstat(1), pstat(8), pstat(7), &
            & pstat(5), total
      99012 FORMAT(/, 5X, "TOTALS", 20X, 8F10.3, 10X, f10.3)
   END IF

   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = pstat(3)
      chead(acnt) = trim(cstat(3)) // " - TOTAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(2)
      chead(acnt) = trim(cstat(2)) // " - TOTAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(4)
      chead(acnt) = trim(cstat(4)) // " - TOTAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(6)
      chead(acnt) = trim(cstat(6)) // " - TOTAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(1)
      chead(acnt) = trim(cstat(1)) // " - TOTAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(8)
      chead(acnt) = trim(cstat(8)) // " - TOTAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(7)
      chead(acnt) = trim(cstat(7)) // " - TOTAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pstat(5)
      chead(acnt) = trim(cstat(5)) // " - TOTAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = total
      chead(acnt) = "TOTAL N - TOTAL STORAGE"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   IF (NUptfg == 1) THEN
      CALL trnvec(i5, NDfct, Mfacta, Mfactb, pdefct)
      !       print out deficits from yield-based plant uptake algorithm
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99013)
         99013 FORMAT(/, 5X, "UPTAKE DEFICITS BY LAYER", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
               &"LOWER", 11X, "ACTIVE GW", 15X, "TOTAL")
         WRITE(Printu, 99014)
         99014 FORMAT(46X, "SNDFC", 15X, "UNDFC", 15X, "LNDFC", 15X, "ANDFC", 15X, "TNDFC")
         WRITE(Printu, 99015) pdefct
      END IF

      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = pdefct(i)
            chead(acnt) = cdefct(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     fluxes

   !     print heading
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99016) Agmaid
      99016 FORMAT(/, "   FLUXES", 12X, a8)
   END IF

   !     atmospheric deposition fluxes and lateral inflows

   !     determine if needed
   latfg = 0
   adfg = 0
   DO i = 1, 5
      IF ((LIamsx(i) >= 1) .OR. (LIno3x(i) >= 1) .OR. (LIslnx(i) >= 1) .OR. (LIsrnx(i) >= 1)) THEN
         latfg = 1
      END IF
   END DO
   DO i = 1, 3
      IF (LIsdnx(i) >= 1) latfg = 1
   END DO

   DO j = 1, 3
      DO i = 1, 2
         n = 4 * (j - 1) + 2 * (i - 1) + 1
         IF ((NIadfg(n)/=0) .OR. (NIadfg(n + 1)/=0)) adfg = 1
      END DO
   END DO

   padall = 0.0
   IF (adfg == 1) THEN
      !       print atmospheric deposition fluxes

      !       print header
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99017)
         99017 FORMAT(/, "     ATMOSPHERIC DEPOSITION    <-------SURFACE", &
               &" LAYER--------><------UPPER LAYER PRIN------>")
         WRITE(Printu, 99018)
         99018 FORMAT(31X, "       DRY       WET     TOTAL       DRY", "       WET     TOTAL")
      END IF

      !       compute amounts
      DO j = 1, 3
         DO i = 1, 2
            n = 4 * (j - 1) + 2 * (i - 1) + 1
            IF ((NIadfg(n)/=0) .OR. (NIadfg(n + 1)/=0)) THEN
               IF (NIadfg(n)/=0) THEN
                  pcfl10(j, i) = NCfx10(j, i, Lev) * Mfacta + Mfactb
               ELSE
                  pcfl10(j, i) = 0.0
               END IF
               IF (NIadfg(n + 1)/=0) THEN
                  pcfl11(j, i) = NCfx11(j, i, Lev) * Mfacta + Mfactb
               ELSE
                  pcfl11(j, i) = 0.0
               END IF
               padtot(j, i) = pcfl10(j, i) + pcfl11(j, i)
               padall = padall + padtot(j, i)
            ELSE
               pcfl10(j, i) = 0.0
               pcfl11(j, i) = 0.0
               padtot(j, i) = 0.0
            END IF
         END DO
      END DO

      !       print fluxes
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99019) pcfl10(2, 1), pcfl11(2, 1), padtot(2, 1), pcfl10(2, 2), &
               & pcfl11(2, 2), padtot(2, 2)
         99019 FORMAT(7X, "NH4-N", 19X, 6(1PE10.3))
         WRITE(Printu, 99020) pcfl10(1, 1), pcfl11(1, 1), padtot(1, 1), pcfl10(1, 2), &
               & pcfl11(1, 2), padtot(1, 2)
         99020 FORMAT(7X, "NO3-N", 19X, 6(1PE10.3))
         WRITE(Printu, 99021) pcfl10(3, 1), pcfl11(3, 1), padtot(3, 1), pcfl10(3, 2), &
               & pcfl11(3, 2), padtot(3, 2)
         99021 FORMAT(7X, "ORGN", 20X, 6(1PE10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcfl10(2, i)
            chead(acnt) = ccfl10(2, i)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcfl11(2, i)
            chead(acnt) = ccfl11(2, i)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = padtot(2, i)
            chead(acnt) = cadtot(2, i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcfl10(1, i)
            chead(acnt) = ccfl10(1, i)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcfl11(1, i)
            chead(acnt) = ccfl11(1, i)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = padtot(1, i)
            chead(acnt) = cadtot(1, i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcfl10(3, i)
            chead(acnt) = ccfl10(3, i)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = pcfl11(3, i)
            chead(acnt) = ccfl11(3, i)
            clen(acnt) = len_trim(chead(acnt))
            acnt = acnt + 1
            aprint(acnt) = padtot(3, i)
            chead(acnt) = cadtot(3, i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     input application flux
   CALL trnvec(i4, NItif(1, Lev), Mfacta, Mfactb, piflx)
   IF (piflx(4) > 0.0) THEN
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         !         print application amount
         WRITE(Printu, 99022)
         99022 FORMAT(/, 5X, "APPLICATIONS", 14X, "   AMMONIA   NITRATE ORGANIC N", &
               "  NITROGEN")
         WRITE(Printu, 99023)
         99023 FORMAT(31X, "      INH3      INO3      IORN ALL FORMS")
         WRITE(Printu, 99024) piflx(2), piflx(1), piflx(3), piflx(4)
         99024 FORMAT(31X, 4F10.3)
      END IF
   END IF
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = piflx(2)
      chead(acnt) = "AMMONIA APPLICATION"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = piflx(1)
      chead(acnt) = "NITRATE APPLICATION"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = piflx(3)
      chead(acnt) = "ORGANIC N APPLICATION"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = piflx(4)
      chead(acnt) = "TOTAL NITROGEN APPLICATION"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   !     lateral inflows
   i = 5
   CALL zipr(i, r0, plitot)
   IF (latfg == 1) THEN
      !       lateral inflows to print
      i = 25
      CALL zipr(i, r0, plifx1)
      CALL zipr(i4, r0, plifx2)
      DO n = 1, 5
         DO i = 1, 4
            plifx1(n, i) = NItlif(n, i, Lev) * Mfacta
            plifx1(n, 5) = plifx1(n, 5) + plifx1(n, i)
            plitot(i) = plitot(i) + plifx1(n, i)
            plitot(5) = plitot(5) + plifx1(n, i)
         END DO
      END DO
      DO n = 1, 3
         plifx2(n) = NSdif(n, Lev) * Mfacta
         plifx2(4) = plifx2(4) + plifx2(n)
         plitot(5) = plitot(5) + plifx2(n)
      END DO
      plitot(1) = plitot(1) + plifx2(2)
      plitot(3) = plitot(3) + plifx2(1)
      plitot(4) = plitot(4) + plifx2(3)

      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         !         print application amount
         WRITE(Printu, 99025)
         99025 FORMAT(/, "     LATERAL INFLOWS       ", &
               "    <---ON---><--------------------SOLUTION-", &
               &"------------------->")
         WRITE(Printu, 99026)
         99026 FORMAT(31X, "<SEDIMENT>   SURFACE     UPPER INTERFLOW", &
               & "     LOWER ACTIVE GW     TOTAL")
         WRITE(Printu, 99027) plifx2(2), (plifx1(i, 1), i = 1, 5), plitot(1)
         99027 FORMAT(7X, "NH4-N IN SOLUTION", 7X, 7(1PE10.3))
         WRITE(Printu, 99028)(plifx1(i, 2), i = 1, 5), plitot(2)
         99028 FORMAT(7X, "NO3(+NO2)-N", 23X, 6(1PE10.3))
         WRITE(Printu, 99029) plifx2(1), (plifx1(i, 3), i = 1, 5), plitot(3)
         99029 FORMAT(7X, "LABILE ORGN", 13X, 7(1PE10.3))
         WRITE(Printu, 99030) plifx2(3), (plifx1(i, 4), i = 1, 5), plitot(4)
         99030 FORMAT(7X, "REFRAC ORGN", 13X, 7(1PE10.3))
         WRITE(Printu, 99031) plifx2(4), (plifx1(i, 5), i = 1, 5), plitot(5)
         99031 FORMAT(5X, "TOTALS", 20X, 7(1PE10.3))
      END IF
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         DO i = 1, 5
            acnt = acnt + 1
            IF (i == 1) THEN
               aprint(acnt) = plifx2(2)
               chead(acnt) = trim(clatins(i)) // " - ON SEDIMENT"
            ELSE IF (i == 3) THEN
               aprint(acnt) = plifx2(1)
               chead(acnt) = trim(clatins(i)) // " - ON SEDIMENT"
            ELSE IF (i == 4) THEN
               aprint(acnt) = plifx2(3)
               chead(acnt) = trim(clatins(i)) // " - ON SEDIMENT"
            ELSE IF (i == 5) THEN
               aprint(acnt) = plifx2(4)
               chead(acnt) = trim(clatins(i)) // " - ON SEDIMENT"
            END IF
            clen(acnt) = len_trim(chead(acnt))
            DO j = 1, 5
               acnt = acnt + 1
               aprint(acnt) = plifx1(i, 1)
               !             CHEAD(ACNT) = TRIM(CLATINS(I)) // ' - ' (jlk 3/2007 - not used)
               chead(acnt) = trim(clatins(i)) // clifx1(i)
               clen(acnt) = len_trim(chead(acnt))
            END DO
            acnt = acnt + 1
            aprint(acnt) = plitot(i)
            chead(acnt) = trim(clatins(i)) // " - TOTAL"
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     solution fluxes

   !     print header
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99032)
      99032 FORMAT(/, "     FLOWS OF N IN SOLUTION    <--SURFACE LAYER--->", &
            &"<-UPPER LAYER PRIN-> INTERFLOW", 10X, "<---LOWER LAYER---->", 9X, "GROUNDWATER")
      WRITE(Printu, 99033)
      99033 FORMAT(31X, "   OUTFLOW      PERC      PERC  TO TRANS", "   OUTFLOW", 16X, &
            & "PERC DEEP PERC", 13X, "OUTFLOW")
   END IF

   !     solution ammonia
   CALL trnvec(i5, NCfx2(1, Lev), Mfacta, Mfactb, pcflx2)
   CALL trnvec(i3, NCfx3(1, Lev), Mfacta, Mfactb, pcflx3)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99034) pcflx2, pcflx3
      99034 FORMAT(7X, "NH4-N IN SOLUTION", 7X, 5(1PE10.3), 10X, 2(1PE10.3), 10X, (1PE10.3))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx2(i)
         chead(acnt) = "NH4-N IN SOLUTION" // ccflx2(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      DO i = 1, 3
         acnt = acnt + 1
         aprint(acnt) = pcflx3(i)
         chead(acnt) = "NH4-N IN SOLUTION" // ccflx3(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     solution nitrate
   CALL trnvec(i5, NCfx4(1, Lev), Mfacta, Mfactb, pcflx4)
   CALL trnvec(i3, NCfx5(1, Lev), Mfacta, Mfactb, pcflx5)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99035) pcflx4, pcflx5
      99035 FORMAT(7X, "NO3(+NO2)-N", 13X, 5(1PE10.3), 10X, 2(1PE10.3), 10X, (1PE10.3))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx4(i)
         chead(acnt) = "NO3+NO2-N" // ccflx2(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      DO i = 1, 3
         acnt = acnt + 1
         aprint(acnt) = pcflx5(i)
         chead(acnt) = "NO3+NO2-N" // ccflx3(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     solution labile organic nitrogen
   CALL trnvec(i5, NCfx13(1, Lev), Mfacta, Mfactb, pcfl13)
   CALL trnvec(i3, NCfx14(1, Lev), Mfacta, Mfactb, pcfl14)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99036) pcfl13, pcfl14
      99036 FORMAT(7X, "LABILE ORGN", 13X, 5(1PE10.3), 10X, 2(1PE10.3), 10X, (1PE10.3))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcfl13(i)
         chead(acnt) = "LABILE ORGN" // ccflx2(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      DO i = 1, 3
         acnt = acnt + 1
         aprint(acnt) = pcfl14(i)
         chead(acnt) = "LABILE ORGN" // ccflx3(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     solution refractory organic nitrogen
   CALL trnvec(i5, NCfx15(1, Lev), Mfacta, Mfactb, pcfl15)
   CALL trnvec(i3, NCfx16(1, Lev), Mfacta, Mfactb, pcfl16)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99037) pcfl15, pcfl16
      99037 FORMAT(7X, "REFRAC ORGN", 13X, 5(1PE10.3), 10X, 2(1PE10.3), 10X, (1PE10.3))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcfl15(i)
         chead(acnt) = "REFRAC ORGN" // ccflx2(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
      DO i = 1, 3
         acnt = acnt + 1
         aprint(acnt) = pcfl16(i)
         chead(acnt) = "REFRAC ORGN" // ccflx3(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     sediment and total fluxes

   !     print header
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99038)
      99038 FORMAT(/, "     OTHER OUTFLOWS", 13X, "<-----SEDIMENT ASSOCIATED", " OUTFLOW----->", &
            10X, &
            &"<------------TOTAL OUTFLOW", "------------->")
      WRITE(Printu, 99039)
      99039 FORMAT(31X, "              LABILE    REFRAC")
      WRITE(Printu, 99040)
      99040 FORMAT(31X, " NH4-N ADS ORGANIC N ORGANIC N     TOTAL", 15X, &
            &"NH4-N     NO3-N      ORGN  NITROGEN")
      WRITE(Printu, 99041)
      99041 FORMAT(31X, "     SDAMA    SDLORN    SDRORN    SOSEDN", 15X, &
            &"PONH4     PONO3     POORN ALL FORMS")
   END IF

   !     print sediment and total fluxes
   CALL trnvec(i3, NCfx1(1, Lev), Mfacta, Mfactb, pcflx1)
   psosd = pcflx1(1) + pcflx1(2) + pcflx1(3)
   pponh4 = pcflx1(2) + pcflx2(1) + pcflx2(5) + pcflx3(3)
   ppono3 = pcflx4(1) + pcflx4(5) + pcflx5(3)
   ppoorn = pcflx1(1) + pcfl13(1) + pcfl13(5) + pcfl14(3) + pcflx1(3) + pcfl15(1) + pcfl15(5) &
         & + pcfl16(3)
   pponit = pponh4 + ppono3 + ppoorn
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99042) pcflx1(2), pcflx1(1), pcflx1(3), psosd, pponh4, ppono3, ppoorn, pponit
      99042 FORMAT(31X, 4(1PE10.3), 10X, 4(1PE10.3))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = pcflx1(2)
      chead(acnt) = "NH4-N ADS - SEDIMENT ASSOC OUTFLOW"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pcflx1(1)
      chead(acnt) = "LABILE ORGN - SEDIMENT ASSOC OUTFLOW"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pcflx1(3)
      chead(acnt) = "REFRAC ORGN - SEDIMENT ASSOC OUTFLOW"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = psosd
      chead(acnt) = "TOTAL N - SEDIMENT ASSOC OUTFLOW"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pponh4
      chead(acnt) = "NH4-N - TOTAL OUTFLOW"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = ppono3
      chead(acnt) = "NO3-N - TOTAL OUTFLOW"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = ppoorn
      chead(acnt) = "ORGN - TOTAL OUTFLOW"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pponit
      chead(acnt) = "NITROGEN - TOTAL OUTFLOW"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   !     reaction fluxes

   IF (ALpnfg == 1) THEN
      !       above-ground and litter layer simulated

      !       above-ground plant return to litter
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99043)
         99043 FORMAT(/, "  ABOVE-GROUND PLANT N RETURN      RETAGN")
      END IF
      CALL trnvec(i1, NCfx24(1, Lev), Mfacta, Mfactb, pcfl24)
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99044) pcfl24
         99044 FORMAT(31X, 1PE10.3)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = pcfl24(1)
         chead(acnt) = "RETAGN"
         clen(acnt) = len_trim(chead(acnt))
      END IF

      !       litter return to labile organic n
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99045)
         WRITE(Printu, 99046)
         99046 FORMAT("               TO LABILE ORGN", 16X, "SRTLLN", 14X, "URTLLN", 54X, &
               "TRTLLN")
      END IF
      CALL trnvec(i3, NCfx25(1, Lev), Mfacta, Mfactb, pcfl25)
      IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99047) pcfl25
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pcfl25(i)
            chead(acnt) = ccfl25(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF

      !       litter return to refractory organic n
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99045)
         WRITE(Printu, 99048)
         99048 FORMAT("               TO REFRAC ORGN", 16X, "SRTRLN", 14X, "URTRLN", 54X, &
               "TRTRLN")
      END IF
      CALL trnvec(i3, NCfx26(1, Lev), Mfacta, Mfactb, pcfl26)
      IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99047) pcfl26
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pcfl26(i)
            chead(acnt) = ccfl26(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     below-ground plant return to labile organic n
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99049)
      WRITE(Printu, 99050)
      99050 FORMAT("               TO LABILE ORGN", 16X, "SRTLBN", 14X, "URTLBN", 14X, "LRTLBN", &
            14X, &
            &"ARTLBN", 14X, "TRTLBN")
   END IF
   CALL trnvec(i5, NCfx27(1, Lev), Mfacta, Mfactb, pcfl27)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcfl27
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcfl27(i)
         chead(acnt) = ccfl27(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     below-ground plant return to refractory organic n
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99049)
      WRITE(Printu, 99051)
      99051 FORMAT("               TO REFRAC ORGN", 16X, "SRTRBN", 14X, "URTRBN", 14X, "LRTRBN", &
            14X, &
            &"ARTRBN", 14X, "TRTRBN")
   END IF
   CALL trnvec(i5, NCfx28(1, Lev), Mfacta, Mfactb, pcfl28)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcfl28
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcfl28(i)
         chead(acnt) = ccfl28(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (ALpnfg == 1) THEN
      !       above-ground ammonia plant uptake
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99052)
         99052 FORMAT(/, "  ABOVE-GRND NH3 PLANT UPTAKE", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
               &"LOWER", 11X, "ACTIVE GW", 15X, "TOTAL")
         WRITE(Printu, 99053)
         99053 FORMAT(45X, "SAMUPA", 14X, "UAMUPA", 14X, "LAMUPA", 14X, "AAMUPA", 14X, "TAMUPA")
      END IF
      CALL trnvec(i5, NCfx21(1, Lev), Mfacta, Mfactb, pcfl21)
      IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcfl21
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = pcfl21(i)
            chead(acnt) = ccfl21(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     below-ground ammonia plant uptake
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99054)
      99054 FORMAT(/, "  BELOW-GRND NH3 PLANT UPTAKE", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
            "LOWER", &
            & 11X, "ACTIVE GW", 15X, "TOTAL")
      WRITE(Printu, 99055)
      99055 FORMAT(45X, "SAMUPB", 14X, "UAMUPB", 14X, "LAMUPB", 14X, "AAMUPB", 14X, "TAMUPB")
   END IF
   CALL trnvec(i5, NCfx23(1, Lev), Mfacta, Mfactb, pcfl23)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcfl23
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcfl23(i)
         chead(acnt) = ccfl23(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (ALpnfg == 1) THEN
      !       above-ground nitrate plant uptake
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99056)
         99056 FORMAT(/, "  ABOVE-GRND NO3 PLANT UPTAKE", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
               &"LOWER", 11X, "ACTIVE GW", 15X, "TOTAL")
         WRITE(Printu, 99057)
         99057 FORMAT(45X, "SNIUPA", 14X, "UNIUPA", 14X, "LNIUPA", 14X, "ANIUPA", 14X, "TNIUPA")
      END IF
      CALL trnvec(i5, NCfx20(1, Lev), Mfacta, Mfactb, pcfl20)
      IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcfl20
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = pcfl20(i)
            chead(acnt) = ccfl20(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     below-ground ammonia plant uptake
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99058)
      99058 FORMAT(/, "  BELOW-GRND NO3 PLANT UPTAKE", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
            "LOWER", &
            & 11X, "ACTIVE GW", 15X, "TOTAL")
      WRITE(Printu, 99059)
      99059 FORMAT(45X, "SNIUPB", 14X, "UNIUPB", 14X, "LNIUPB", 14X, "ANIUPB", 14X, "TNIUPB")
   END IF
   CALL trnvec(i5, NCfx22(1, Lev), Mfacta, Mfactb, pcfl22)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcfl22
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcfl22(i)
         chead(acnt) = ccfl22(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     denitrification
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99060)
      99060 FORMAT(/, "              DENITRIFICATION", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
            "LOWER", &
            & 11X, "ACTIVE GW", 15X, "TOTAL")
      WRITE(Printu, 99061)
      99061 FORMAT(46X, "SDENI", 15X, "UDENI", 15X, "LDENI", 15X, "ADENI", 15X, "TDENI")
   END IF
   CALL trnvec(i5, NCfx6(1, Lev), Mfacta, Mfactb, pcflx6)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcflx6
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx6(i)
         chead(acnt) = ccflx6(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     nitrification
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99062)
      99062 FORMAT(/, "            NH3 NITRIFICATION", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
            "LOWER", &
            & 11X, "ACTIVE GW", 15X, "TOTAL")
      WRITE(Printu, 99063)
      99063 FORMAT(45X, "SAMNIT", 14X, "UAMNIT", 14X, "LAMNIT", 14X, "AAMNIT", 14X, "TAMNIT")
   END IF
   CALL trnvec(i5, NCfx7(1, Lev), Mfacta, Mfactb, pcflx7)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcflx7
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx7(i)
         chead(acnt) = ccflx7(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     ammonia immobilization
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99064)
      99064 FORMAT(/, "           NH3 IMMOBILIZATION", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
            "LOWER", &
            & 11X, "ACTIVE GW", 15X, "TOTAL")
      WRITE(Printu, 99065)
      99065 FORMAT(45X, "SAMIMB", 14X, "UAMIMB", 14X, "LAMIMB", 14X, "AAMIMB", 14X, "TAMIMB")
   END IF
   CALL trnvec(i5, NCfx8(1, Lev), Mfacta, Mfactb, pcflx8)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcflx8
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx8(i)
         chead(acnt) = ccflx8(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     orrganic n mineralization to ammonia
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99066)
      99066 FORMAT(/, "          ORGN MINERALIZATION", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
            "LOWER", &
            & 11X, "ACTIVE GW", 15X, "TOTAL")
      WRITE(Printu, 99067)
      99067 FORMAT(45X, "SORNMN", 14X, "UORNMN", 14X, "LORNMN", 14X, "AORNMN", 14X, "TORNMN")
   END IF
   CALL trnvec(i5, NCfx9(1, Lev), Mfacta, Mfactb, pcflx9)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcflx9
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx9(i)
         chead(acnt) = ccflx9(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     nitrate immobilization
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99068)
      99068 FORMAT(/, "           NO3 IMMOBILIZATION", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
            "LOWER", &
            & 11X, "ACTIVE GW", 15X, "TOTAL")
      WRITE(Printu, 99069)
      99069 FORMAT(45X, "SNIIMB", 14X, "UNIIMB", 14X, "LNIIMB", 14X, "ANIIMB", 14X, "TNIIMB")
   END IF
   CALL trnvec(i5, NCfx17(1, Lev), Mfacta, Mfactb, pcfl17)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcfl17
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcfl17(i)
         chead(acnt) = ccfl17(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     refractory conversion
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99070)
      99070 FORMAT(/, "  LABILE/REFR ORGN CONVERSION", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
            "LOWER", &
            & 11X, "ACTIVE GW", 15X, "TOTAL")
      WRITE(Printu, 99071)
      99071 FORMAT(45X, "SREFON", 14X, "UREFON", 14X, "LREFON", 14X, "AREFON", 14X, "TREFON")
   END IF
   CALL trnvec(i5, NCfx19(1, Lev), Mfacta, Mfactb, pcfl19)
   IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcfl19
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcfl19(i)
         chead(acnt) = ccfl19(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (FIxnfg == 1) THEN
      !       nitrogen fixation is turned on
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99072)
         99072 FORMAT(/, "            NITROGEN FIXATION", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
               &"LOWER", 11X, "ACTIVE GW", 15X, "TOTAL")
         WRITE(Printu, 99073)
         99073 FORMAT(45X, " SFIXN", 14X, " UFIXN", 14X, " LFIXN", 14X, " AFIXN", 14X, " TFIXN")
      END IF
      CALL trnvec(i5, NCfx12(1, Lev), Mfacta, Mfactb, pcfl12)
      IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcfl12
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = pcfl12(i)
            chead(acnt) = ccfl12(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   IF (AMvofg == 1) THEN
      !       ammonia volatilization is turned on
      IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
         WRITE(Printu, 99074)
         99074 FORMAT(/, "           NH3 VOLATILIZATION", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
               &"LOWER", 11X, "ACTIVE GW", 15X, "TOTAL")
         WRITE(Printu, 99075)
         99075 FORMAT(45X, "SAMVOL", 14X, "UAMVOL", 14X, "LAMVOL", 14X, "AAMVOL", 14X, "TAMVOL")
      END IF
      CALL trnvec(i5, NCfx18(1, Lev), Mfacta, Mfactb, pcfl18)
      IF (Printu > 0 .AND. PFlag(10) <= Lev) WRITE(Printu, 99015) pcfl18
      IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = pcfl18(i)
            chead(acnt) = ccfl18(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     nitrogen balance check and report
   IF (Unitfg == 1) THEN
      !       english
      unitid = "   LB/AC"
   ELSE
      !       metric
      unitid = "   KG/HA"
   END IF

   !     convert storages to external units for balance
   nstors = TOtn(Lev) * Mfacta + Mfactb
   nstor = TOtn(1) * Mfacta + Mfactb

   !     find the net output of nitrogen from the pls
   matin = padall + piflx(4) + plitot(5)
   !       nitrogen fixation is turned on
   IF (FIxnfg == 1) matin = matin + pcfl12(5)
   matdif = matin - pponit - pcflx6(5) - pcflx3(2) - pcflx5(2) - pcfl14(2) - pcfl16(2)
   !       ammonia volatilization is turned on
   IF (AMvofg == 1) matdif = matdif - pcfl20(5)

   CALL balchk(i1, LSno, DAtim, MEssu, Printu, MSgfl, nstors, nstor, matin, matdif, unitid, i1, &
         & NWcnt(1))

   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(10) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'PERLND  ',LSNO,'NITR    ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "PERLND  ", LSno, "NITR    ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(10) = -BFlag(10)
      END IF
      !       WRITE (BINU) I1,'PERLND  ', LSNO,'NITR    ',UNITFG,
      !    1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "PERLND  ", LSno, "NITR    ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99015 FORMAT(31X, 5(10X, 1PE10.3))
   99045 FORMAT(/, "        LITTER PLANT N RETURN", 15X, "SURFACE", 10X, "UPPER PRIN", 55X, &
         "TOTAL")
   99047 FORMAT(41X, 1PE10.3, 10X, 1PE10.3, 50X, 1PE10.3)
   99049 FORMAT(/, "  BELOW-GROUND PLANT N RETURN", 15X, "SURFACE", 10X, "UPPER PRIN", 15X, &
         "LOWER", &
         & 11X, "ACTIVE GW", 15X, "TOTAL")

END SUBROUTINE nitprt


SUBROUTINE nitrpb
   USE hspf_scratch_cplni, ONLY: &
         amimb, &
         amimbx, &
         amnit, &
         amnitx, &
         amupa, &
         amupax, &
         amupb, &
         amupbx, &
         amvol, &
         amvolx, &
         denif, &
         denifx, &
         ivl1, &
         nfixfp, &
         nfixfx, &
         niaddr, &
         niaddx, &
         niadep, &
         niadpx, &
         niadwt, &
         niadwx, &
         niimb, &
         niimbx, &
         nitif, &
         nitifx, &
         niupa, &
         niupax, &
         niupb, &
         niupbx, &
         nuptg, &
         nuptgx, &
         ornmn, &
         ornmnx, &
         osdnfp, &
         poamfp, &
         ponfp, &
         ponh4, &
         ponifp, &
         ponitr, &
         pono3, &
         poonfp, &
         poorn, &
         refron, &
         retagn, &
         rfronx, &
         rtagnx, &
         rtlbn, &
         rtlbnx, &
         rtlln, &
         rtllnx, &
         rtrbn, &
         rtrbnx, &
         rtrln, &
         rtrlnx, &
         sdnfp, &
         sedn, &
         sosedn, &
         ssams, &
         ssamsx, &
         ssno3, &
         ssno3x, &
         sssln, &
         ssslnx, &
         sssrn, &
         sssrnx, &
         tdnifp, &
         tsams, &
         tsamsx, &
         tsno3, &
         tsno3x, &
         tssln, &
         tsslnx, &
         tssrn, &
         tssrnx
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section NITR.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NITR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section nitr
   DO j = 1, 3
      IF (SDnfp(j) >= 1) PAd(SDnfp(j) + IVl1) = SEdn(j)
   END DO

   DO j = 1, 5
      IF (TSamsx(j) >= 1) PAd(TSamsx(j) + IVl1) = TSams(j)

      IF (TSno3x(j) >= 1) PAd(TSno3x(j) + IVl1) = TSno3(j)

      IF (TSslnx(j) >= 1) PAd(TSslnx(j) + IVl1) = TSsln(j)

      IF (TSsrnx(j) >= 1) PAd(TSsrnx(j) + IVl1) = TSsrn(j)

      IF (DEnifx(j) >= 1) PAd(DEnifx(j) + IVl1) = DEnif(j)

      IF (AMnitx(j) >= 1) PAd(AMnitx(j) + IVl1) = AMnit(j)

      IF (AMimbx(j) >= 1) PAd(AMimbx(j) + IVl1) = AMimb(j)

      IF (ORnmnx(j) >= 1) PAd(ORnmnx(j) + IVl1) = ORnmn(j)

      IF (NFixfp(j) >= 1) PAd(NFixfp(j) + IVl1) = NFixfx(j)

      IF (NIimbx(j) >= 1) PAd(NIimbx(j) + IVl1) = NIimb(j)

      IF (AMvolx(j) >= 1) PAd(AMvolx(j) + IVl1) = AMvol(j)

      IF (RFronx(j) >= 1) PAd(RFronx(j) + IVl1) = REfron(j)

      IF (NIupax(j) >= 1) PAd(NIupax(j) + IVl1) = NIupa(j)

      IF (AMupax(j) >= 1) PAd(AMupax(j) + IVl1) = AMupa(j)

      IF (NIupbx(j) >= 1) PAd(NIupbx(j) + IVl1) = NIupb(j)

      IF (AMupbx(j) >= 1) PAd(AMupbx(j) + IVl1) = AMupb(j)

      IF (RTlbnx(j) >= 1) PAd(RTlbnx(j) + IVl1) = RTlbn(j)

      IF (RTrbnx(j) >= 1) PAd(RTrbnx(j) + IVl1) = RTrbn(j)
   END DO

   DO j = 1, 3
      IF (SSamsx(j) >= 1) PAd(SSamsx(j) + IVl1) = SSams(j)

      IF (SSno3x(j) >= 1) PAd(SSno3x(j) + IVl1) = SSno3(j)

      IF (SSslnx(j) >= 1) PAd(SSslnx(j) + IVl1) = SSsln(j)

      IF (SSsrnx(j) >= 1) PAd(SSsrnx(j) + IVl1) = SSsrn(j)

      IF (RTllnx(j) >= 1) PAd(RTllnx(j) + IVl1) = RTlln(j)

      IF (RTrlnx(j) >= 1) PAd(RTrlnx(j) + IVl1) = RTrln(j)

      DO i = 1, 2
         IF (NIaddx(j, i) >= 1) PAd(NIaddx(j, i) + IVl1) = NIaddr(j, i)
         IF (NIadwx(j, i) >= 1) PAd(NIadwx(j, i) + IVl1) = NIadwt(j, i)
         IF (NIadpx(j, i) >= 1) PAd(NIadpx(j, i) + IVl1) = NIadep(j, i)
      END DO
   END DO

   DO j = 1, 4
      IF (NUptgx(j) >= 1) PAd(NUptgx(j) + IVl1) = NUptg(j)

      IF (NItifx(j) >= 1) PAd(NItifx(j) + IVl1) = NItif(j, 1)
   END DO

   IF (OSdnfp >= 1) PAd(OSdnfp + IVl1) = SOsedn

   IF (POnifp >= 1) PAd(POnifp + IVl1) = POno3

   IF (POamfp >= 1) PAd(POamfp + IVl1) = POnh4

   IF (POonfp >= 1) PAd(POonfp + IVl1) = POorn

   IF (POnfp >= 1) PAd(POnfp + IVl1) = POnitr

   IF (TDnifp >= 1) PAd(TDnifp + IVl1) = DEnif(5)

   IF (RTagnx >= 1) PAd(RTagnx + IVl1) = REtagn

END SUBROUTINE nitrpb


SUBROUTINE nitrpt
   USE hspf_scratch_cplni, ONLY: &
         agplnx, &
         agpltn, &
         an, &
         anfp, &
         in, &
         infp, &
         ivl1, &
         litrnx, &
         littrn, &
         ln, &
         lnfp, &
         ndfct, &
         ndfctx, &
         sn, &
         snfp, &
         tn, &
         tnfp, &
         tnit, &
         tnitfp, &
         tntfp, &
         totnit, &
         un, &
         unfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section NITR.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NITR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section nitr

   IF (AGplnx >= 1) PAd(AGplnx + IVl1) = AGpltn

   IF (LItrnx >= 1) PAd(LItrnx + IVl1) = LIttrn

   DO j = 1, 8
      IF (SNfp(j) >= 1) PAd(SNfp(j) + IVl1) = SN(j)

      IF (UNfp(j) >= 1) PAd(UNfp(j) + IVl1) = UN(j)

      IF (LNfp(j) >= 1) PAd(LNfp(j) + IVl1) = LN(j)

      IF (ANfp(j) >= 1) PAd(ANfp(j) + IVl1) = AN(j)

      IF (TNfp(j) >= 1) PAd(TNfp(j) + IVl1) = TN(j)
   END DO

   DO j = 1, 4
      IF (INfp(j) >= 1) PAd(INfp(j) + IVl1) = IN(j)
   END DO

   DO j = 1, 5
      IF (NDfctx(j) >= 1) PAd(NDfctx(j) + IVl1) = NDfct(j)

      IF (TNtfp(j) >= 1) PAd(TNtfp(j) + IVl1) = TNit(j)
   END DO

   IF (TNitfp >= 1) PAd(TNitfp + IVl1) = TOtnit

END SUBROUTINE nitrpt


SUBROUTINE nitrst(Lev)
   USE hspf_scratch_cplni, ONLY: &
         in, &
         ncfx1, &
         ncfx10, &
         ncfx11, &
         ncfx12, &
         ncfx13, &
         ncfx14, &
         ncfx15, &
         ncfx16, &
         ncfx17, &
         ncfx18, &
         ncfx19, &
         ncfx2, &
         ncfx20, &
         ncfx21, &
         ncfx22, &
         ncfx23, &
         ncfx24, &
         ncfx25, &
         ncfx26, &
         ncfx27, &
         ncfx28, &
         ncfx3, &
         ncfx4, &
         ncfx5, &
         ncfx6, &
         ncfx7, &
         ncfx8, &
         ncfx9, &
         nitif, &
         nitlif, &
         nsdif, &
         totn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables
   !     used in material balance check for section nitr

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION NITR2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i3, i4, i5, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i3 = 3
   i4 = 4
   i5 = 5

   !     set flux accumulators to zero

   CALL setvec(i4, 0.0, NItif(1, Lev))

   DO i = 1, 4
      CALL setvec(i5, 0.0, NItlif(1, i, Lev))
   END DO

   CALL setvec(i3, 0.0, NSdif(1, Lev))

   CALL setvec(i3, 0.0, NCfx1(1, Lev))

   CALL setvec(i5, 0.0, NCfx2(1, Lev))

   CALL setvec(i3, 0.0, NCfx3(1, Lev))

   CALL setvec(i5, 0.0, NCfx4(1, Lev))

   CALL setvec(i3, 0.0, NCfx5(1, Lev))

   CALL setvec(i5, 0.0, NCfx6(1, Lev))

   CALL setvec(i5, 0.0, NCfx7(1, Lev))

   CALL setvec(i5, 0.0, NCfx8(1, Lev))

   CALL setvec(i5, 0.0, NCfx9(1, Lev))

   DO j = 1, 3
      DO i = 1, 2
         NCfx10(j, i, Lev) = 0.0
         NCfx11(j, i, Lev) = 0.0
      END DO
   END DO

   CALL setvec(i5, 0.0, NCfx12(1, Lev))

   CALL setvec(i5, 0.0, NCfx13(1, Lev))

   CALL setvec(i3, 0.0, NCfx14(1, Lev))

   CALL setvec(i5, 0.0, NCfx15(1, Lev))

   CALL setvec(i3, 0.0, NCfx16(1, Lev))

   CALL setvec(i5, 0.0, NCfx17(1, Lev))

   CALL setvec(i5, 0.0, NCfx18(1, Lev))

   CALL setvec(i5, 0.0, NCfx19(1, Lev))

   CALL setvec(i5, 0.0, NCfx20(1, Lev))

   CALL setvec(i5, 0.0, NCfx21(1, Lev))

   CALL setvec(i5, 0.0, NCfx22(1, Lev))

   CALL setvec(i5, 0.0, NCfx23(1, Lev))

   CALL setvec(i1, 0.0, NCfx24(1, Lev))

   CALL setvec(i3, 0.0, NCfx25(1, Lev))

   CALL setvec(i3, 0.0, NCfx26(1, Lev))

   CALL setvec(i5, 0.0, NCfx27(1, Lev))

   CALL setvec(i5, 0.0, NCfx28(1, Lev))

   !     keep storage in state variable used for
   !     material balance check

   TOtn(Lev) = TOtn(1)

END SUBROUTINE nitrst


SUBROUTINE nitrxn(Lsno, Msgfl, Datim, Messu, Itmaxa, Gnpm, Brxnfg, Crxnfg, Forafg, Tmp, Moistm, &
      & Soilm, Npm, Layid, Kpln, Nuptfg, Fixnfg, Alpnfg, Amvofg, Nuptg, Nmxrat, Wiltpt, &
      & Ornpm, Kvol, Thvol, Trfvol, Ksat, Csat, Kret, Kretf, Anutf, Smst, Ndefc, Nwcnt, &
      & Necnt, Agpltn, Nit, Nitrxf)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform reactions on nitrogen forms

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Itmaxa
   REAL, INTENT(IN), DIMENSION(11) :: Gnpm
   INTEGER, INTENT(IN) :: Brxnfg
   INTEGER, INTENT(IN) :: Crxnfg
   INTEGER, INTENT(IN) :: Forafg
   REAL, INTENT(IN) :: Tmp
   REAL, INTENT(IN) :: Moistm
   REAL, INTENT(IN) :: Soilm
   REAL, INTENT(INOUT), DIMENSION(11) :: Npm
   CHARACTER(4), INTENT(IN) :: Layid
   REAL, INTENT(IN) :: Kpln
   INTEGER, INTENT(IN) :: Nuptfg
   INTEGER, INTENT(IN) :: Fixnfg
   INTEGER, INTENT(IN) :: Alpnfg
   INTEGER, INTENT(IN) :: Amvofg
   REAL, INTENT(IN) :: Nuptg
   REAL, INTENT(IN) :: Nmxrat
   REAL, INTENT(IN) :: Wiltpt
   REAL, INTENT(IN), DIMENSION(4) :: Ornpm
   REAL, INTENT(IN) :: Kvol
   REAL, INTENT(IN) :: Thvol
   REAL, INTENT(IN) :: Trfvol
   REAL, INTENT(IN), DIMENSION(4) :: Ksat
   REAL, INTENT(IN), DIMENSION(4) :: Csat
   REAL, INTENT(IN) :: Kret
   REAL, INTENT(IN) :: Kretf
   REAL, INTENT(IN) :: Anutf
   REAL, INTENT(IN) :: Smst
   REAL, INTENT(INOUT) :: Ndefc
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Nwcnt
   INTEGER, INTENT(INOUT), DIMENSION(1) :: Necnt
   REAL, INTENT(INOUT) :: Agpltn
   REAL, INTENT(INOUT), DIMENSION(8) :: Nit
   REAL, INTENT(INOUT), DIMENSION(16) :: Nitrxf

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LSNO   - land segment number of PERLND
   !     MSGFL  - fortran unit number of HSPF message file
   !     DATIM  - date and time of day
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     ITMAXA - maximum number of iterations allowed for convergence of
   !              Freundlich method for ammonia adsorption/desorption
   !     GNPM   - general nitrogen parameters
   !     BRXNFG - flag indicating whether biological reaction fluxes are
   !              recalculated this interval
   !     CRXNFG - flag indicating whether chemical reaction fluxes are
   !              recalculated this interval (adsorption/desorption)
   !     FORAFG - flag indicating which method is used to calculate adsorption/
   !              desorption - 1: first-order rates; 2: single-valued Freundlich
   !     TMP    - soil temperature in this layer
   !     MOISTM - soil moisture in this layer (lb or kg)
   !     SOILM  - soil mass of this layer (lb or kg)
   !     NPM    - nitrogen parameters for this layer
   !     LAYID  - character identifier for this layer
   !     KPLN   - first-order plant-uptake parameter for this layer
   !     NUPTFG - flag indicating which method is used to calculate plant uptake
   !              0: first-order rate; 1: yield-based algorithm;
   !              2 or -2: half-saturation (Michaelis-Menton) kinetics
   !     FIXNFG - flag to turn on/off nitrogen fixation (NUPTFG= 1 only)
   !     ALPNFG - flag to turn on/off above-ground and litter n compartments
   !     AMVOFG - flag to turn on/off ammonia volatilization
   !     NUPTG  - plant uptake target for this layer (NUPTFG= 1)
   !     NMXRAT - ratio of maximum plant uptake to target uptake (NUPTFG= 1)
   !     WILTPT - wilting point: soil moisture cutoff for plant uptake for this
   !              layer (NUPTFG= 1)
   !     ORNPM  - organic n parameters for this layer
   !     KVOL   - first-order ammonia volatilization rate for this layer
   !     THVOL  - temperature correction coefficient for ammonia volatilization
   !     TRFVOL - reference temperature for ammonia volatilization
   !     KSAT   - max rate parameters for half-saturation kinetics for this layer
   !     CSAT   - half-saturation constants for this layer
   !     KRET   - plant N return rate for this layer
   !     KRETF  - refractory fraction of plant N return
   !     ANUTF  - above-ground plant uptake fraction
   !     SMST   - soil moisture storage in inches
   !     NDEFC  - cumulative plant uptake deficit for this layer (NUPTFG= 1)
   !     NWCNT  - warning counts
   !     NECNT  - error count
   !     AGPLTN - above-ground plant n storage
   !     NIT    - storages of each species of nitrogen in this layer
   !     NITRXF - current reaction fluxes for this layer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(4), DIMENSION(5), SAVE :: nh4id

   !  + + + LOCAL VARIABLES + + +
   REAL :: adsam, agutf, amad, amconc, amcy, amdefc, ammif, amsu, amsulo, amvo, cmaxam, csiam, &
         & csini, csuam, csuni, deni, desam, dif35, frac, immam, immni, kadam, kam, kamk, kdni, &
         & kdnik, kdsam, kf1am, kimam, kimamk, kimni, kimnik, klon, kni, knik, konlr, konlrk, &
         & kplnk, kron, ksiam, ksiamk, ksini, ksinik, ksuam, ksuamk, ksuni, ksunik, kvolk, maxupt, &
         & n1iam, nfix, nh4utf, niconc, nitrf, no3, no3utf, plon, pltn, pret, pretl, pretr, pron, &
         & rfon, slon, sron, tamad, tamsu, tfrac, thkada, thkam, thkdni, thkdsa, thkima, thkimn, &
         & thkni, thnlr, thpln, tlon, tnh4, tno3
   CHARACTER(4) :: chstr
   CHARACTER(1), DIMENSION(4) :: chstr1
   INTEGER :: i4, sclu, sgrp
   REAL :: tplon, tpltn, tron, utam, utama, utamab, utamfr, utnact, utni, utnia, utntot, xfixam, &
         & xmaxam

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA nh4id/"AMMO", "NIUM", "    ", "    ", "    "/

   !  + + + EXTERNALS + + +
   EXTERNAL firord, omsg, omstc, omstd, omsti, omstr, sv

   !     + + + HISTORY + + +
   !     10/16/2008  PBD prevent divide by zero error if storages
   !                 are practically zero

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     write(messu,*) 'into HPERNIT:NITRXN'
   i4 = 4
   sclu = 310
   !     assign values to local variables where necessary
   !     general parameters
   no3utf = Gnpm(1)
   nh4utf = Gnpm(2)
   thpln = Gnpm(3)
   thkdsa = Gnpm(4)
   thkada = Gnpm(5)
   thkimn = Gnpm(6)
   thkam = Gnpm(7)
   thkdni = Gnpm(8)
   thkni = Gnpm(9)
   thkima = Gnpm(10)
   cmaxam = Gnpm(11)

   !     layer specific parameters
   kdsam = Npm(1)
   kadam = Npm(2)
   kimni = Npm(3)
   kam = Npm(4)
   kdni = Npm(5)
   kni = Npm(6)
   kimam = Npm(7)
   xfixam = Npm(8)
   xmaxam = Npm(9)
   kf1am = Npm(10)
   n1iam = Npm(11)

   !     organic nitrogen parameters
   klon = Ornpm(1)
   kron = Ornpm(2)
   konlr = Ornpm(3)
   thnlr = Ornpm(4)

   !     saturation kinetics parameters
   ksuni = Ksat(1)
   ksuam = Ksat(2)
   ksini = Ksat(3)
   ksiam = Ksat(4)
   csuni = Csat(1)
   csuam = Csat(2)
   csini = Csat(3)
   csiam = Csat(4)

   !     layer specific storages of nitrogen
   plon = Nit(1)
   amad = Nit(2)
   amsu = Nit(3)
   no3 = Nit(4)
   pltn = Nit(5)
   slon = Nit(6)
   pron = Nit(7)
   sron = Nit(8)

   !     layer specific reaction fluxes
   adsam = Nitrxf(1)
   desam = Nitrxf(2)
   ammif = Nitrxf(3)
   immam = Nitrxf(4)
   utam = Nitrxf(5)
   immni = Nitrxf(6)
   utni = Nitrxf(7)
   nitrf = Nitrxf(8)
   deni = Nitrxf(9)
   amvo = Nitrxf(10)
   rfon = Nitrxf(11)
   pretl = Nitrxf(12)
   pretr = Nitrxf(13)
   utama = Nitrxf(14)
   utnia = Nitrxf(15)
   nfix = Nitrxf(16)

   !     set other needed local variables
   utntot = utni + utam
   IF (Alpnfg == 1) THEN
      !       above-ground and litter compartments being simulated
      agutf = Anutf
   ELSE
      !       no above-ground plant uptake
      agutf = 0.0
   END IF

   !     write(messu,*) '  in HPERNIT:NITRXN at CRXNFG'
   IF (Crxnfg == 1) THEN
      !       chemical (adsorption/desorption) fluxes are
      !       recalculated this interval
      IF (Forafg/=1) THEN
         !         ammonium is adsorbed/desorbed by first order kinetics
         !         with this method the adsorption/desorption fluxes are
         !         calculated every cnumn intervals in units of the basic
         !         simulation interval (mass/area-ivl); the updating of the
         !         storages is done every interval

         CALL firord(Tmp, Moistm, kdsam, kadam, thkdsa, thkada, amsu, amad, adsam, desam)
      ELSE
         !         ammonium is adsorbed/desorbed using the single value
         !         freundlich method
         !         with this method the adsorption/desorption is instantaneous
         !         and is done every cnumn intervals.  because this method is
         !         instantaneous, no updating of the storages is done during
         !         intermediate intervals

         !         total ammonium
         tnh4 = amad + amsu

         CALL sv(Moistm, Soilm, tnh4, xfixam, cmaxam, xmaxam, kf1am, n1iam, Lsno, Messu, Msgfl, &
               & Datim, Itmaxa, nh4id, Layid, amsu, Necnt(1), amcy, amad)

         !         zero fluxes since this method is based on
         !         instantaneous equilibrium
         adsam = 0.0
         desam = 0.0

         !         any crystalline ammonium formed is considered adsorbed
         amad = amad + amcy

      END IF

   END IF

   !     write(messu,*) '  in HPERNIT:NITRXN at BRXNFG'
   IF (Brxnfg == 1) THEN
      !       biochemical transformation fluxes are recalculated
      !       this interval

      IF ((Tmp > 4.0) .AND. (Moistm > 100.0)) THEN
         !         there is sufficient soil layer temperature (in deg c)
         !         and moisture for biochemical transformations to occur

         IF (Tmp < 35.0) THEN
            !           soil layer temperature in deg c is less than
            !           optimum, modify inputted first order reaction rates
            !           decrease the inputted first order reaction rates
            !           by the modified arrhenius equation
            dif35 = Tmp - 35.0
            kdnik = kdni * thkdni**dif35
            kimamk = kimam * thkima**dif35
            kimnik = kimni * thkimn**dif35
            kamk = kam * thkam**dif35
            !             first order plant uptake
            IF (Nuptfg == 0) kplnk = Kpln * thpln**dif35
            knik = kni * thkni**dif35
            konlrk = konlr * thnlr**dif35
            IF ((Nuptfg == 2) .OR. (Nuptfg == -2)) THEN
               !             max rates for saturation kinetics
               ksunik = ksuni * thpln**dif35
               ksuamk = ksuam * thpln**dif35
               ksinik = ksini * thkimn**dif35
               ksiamk = ksiam * thkima**dif35
            ELSE
               !             zero rates
               ksunik = 0.0
               ksuamk = 0.0
               ksinik = 0.0
               ksiamk = 0.0
            END IF
         ELSE
            !           soil layer temperature in deg c is at optimum,
            !           use inputted first order reaction rates
            kdnik = kdni
            kimamk = kimam
            kimnik = kimni
            kamk = kam
            !             first order plant uptake
            IF (Nuptfg == 0) kplnk = Kpln
            knik = kni
            konlrk = konlr
            IF ((Nuptfg == 2) .OR. (Nuptfg == -2)) THEN
               !             max rates for saturation kinetics
               ksunik = ksuni
               ksuamk = ksuam
               ksinik = ksini
               ksiamk = ksiam
            ELSE
               !             zero rates
               ksunik = 0.0
               ksuamk = 0.0
               ksinik = 0.0
               ksiamk = 0.0
            END IF
         END IF

         IF (Amvofg == 1) THEN
            !           temperature correction for ammonia volatilization
            kvolk = Kvol * Thvol**(Tmp - Trfvol)
         ELSE
            !           zero rate
            kvolk = 0.0
         END IF

         !         recompute transformation fluxes.  this is done every
         !         bnumn intervals in units of the basic simulation
         !         interval (mass/area-ivl); however, the updating
         !         of the storages is done every interval;  the exception
         !         is nitrogen fixation, which is recomputed every interval

         !         nitrification
         nitrf = amsu * knik

         !         denitrification
         deni = no3 * kdnik

         !         organic nitrogen ammonification
         ammif = plon * kamk

         !         ammonia volatilization
         amvo = amsu * kvolk

         !         conversion of particulate labile organic n to refractory
         rfon = plon * konlrk

         !         plant nitrogen return - not temperature-adjusted
         pret = pltn * Kret
         pretr = pret * Kretf
         pretl = pret - pretr

         IF ((Nuptfg == 0) .OR. (Nuptfg == 1)) THEN
            !           immobilization is first-order

            !           nitrate immobilization
            immni = no3 * kimnik

            !           ammonium immobilization
            immam = amsu * kimamk

         ELSE IF ((Nuptfg == 2) .OR. (Nuptfg == -2)) THEN
            !           immobilization is half-saturation kinetics

            !           compute current concentrations
            niconc = no3 / Moistm * 1.0E6
            amconc = amsu / Moistm * 1.0E6

            !           nitrate immobilization
            IF (niconc <= 0.0) THEN
               !             no nitrate present
               immni = 0.0
            ELSE
               !             nitrate present
               immni = ksinik * niconc / (csini + niconc)
               immni = immni * Moistm / 1.0E6
            END IF

            !           ammonium immobilization
            IF (amconc <= 0.0) THEN
               !             no solution ammonia present
               immam = 0.0
            ELSE
               !             solution ammonia present
               immam = ksiamk * amconc / (csiam + amconc)
               immam = immam * Moistm / 1.0E6
            END IF

         END IF

         IF (Nuptfg == 0) THEN
            !           plant uptake is first-order

            !           plant uptake of nitrate
            utni = no3 * kplnk * no3utf

            !           plant uptake of ammonium
            utam = amsu * kplnk * nh4utf

         ELSE IF (Nuptfg == 1) THEN
            !           plant uptake is yield-based

            IF (Smst >= Wiltpt) THEN
               !             soil moisture is at or above wilting point

               !             try to take up optimum target plus seasonal deficit
               utntot = Nuptg + Ndefc

               !             make sure maximum rate is not exceeded
               maxupt = Nuptg * Nmxrat
               !               reduce to maximum rate
               IF (utntot > maxupt) utntot = maxupt
            ELSE
               !             soil moisture is below wilting point
               utntot = 0.0
            END IF

            !           divide total target between nitrate and ammonia
            utni = utntot * no3utf
            utam = utntot * nh4utf

         ELSE IF ((Nuptfg == 2) .OR. (Nuptfg == -2)) THEN
            !           plant uptake uses saturation kinetics

            !           nitrate
            IF (niconc <= 0.0) THEN
               !             no nitrate present
               utni = 0.0
            ELSE
               !             nitrate present
               utni = ksunik * niconc / (csuni + niconc)
               utni = utni * Moistm / 1.0E6
            END IF

            !           ammonia
            IF (amconc <= 0.0) THEN
               !             no solution ammonia present
               utam = 0.0
            ELSE
               !             solution ammonia present
               utam = ksuamk * amconc / (csuam + amconc)
               utam = utam * Moistm / 1.0E6
            END IF

         END IF

         IF (Alpnfg == 1) THEN
            !           divide plant uptake into above- and below-ground
            utama = utam * agutf
            utam = utam - utama
            utnia = utni * agutf
            utni = utni - utnia
         END IF
      ELSE
         !         there are no biochemical transformations occurring due
         !         to either low temperatures or low moisture
         !         zero fluxes
         deni = 0.0
         immni = 0.0
         ammif = 0.0
         immam = 0.0
         utni = 0.0
         nitrf = 0.0
         utam = 0.0
         amvo = 0.0
         rfon = 0.0
         pretl = 0.0
         pretr = 0.0
         utama = 0.0
         utnia = 0.0
         utntot = 0.0

      END IF
   END IF

   !     update all storages to account for fluxes - done every
   !     interval; check and fix any storages that may be negative

   !     initalize the fraction used to change any negative storages
   !     that may have been computed; frac also acts as a flag
   !     indicating negative storages were projected (when < 1.0)
   frac = 1.0

   !     calculate temporary particulate labile organic nitrogen in storage
   !       set to zero if practically zero
   IF (abs(plon) < 1.0E-20) plon = 0.0
   tplon = plon - ammif + immam + immni + pretl - rfon

   !     write(messu,*) '  in HPERNIT:NITRXN at TPLON'
   IF (tplon < 0.0) THEN
      !       negative storage value is unrealistic
      !       calculate that fraction of the flux that is
      !       needed to make the storage zero
      IF (abs(plon - tplon) > 1E-20) frac = plon / (plon - tplon)

      !       write a warning that the organic nitrogen value will
      !       be fixed up so that it does not go negative

      CALL omstd(Datim)
      CALL omsti(Lsno)
      CALL omstr(frac)
      CALL omstr(plon)
      CALL omstr(tplon)
      CALL omstr(ammif)
      CALL omstr(immam)
      CALL omstr(immni)
      CALL omstr(pretl)
      CALL omstr(rfon)
      chstr = Layid
      CALL omstc(i4, chstr1)
      sgrp = 2
      CALL omsg(Messu, Msgfl, sclu, sgrp, Nwcnt(3))

   END IF

   !     calculate temporary adsorbed ammonium in storage
   !       set to zero if practically zero
   IF (abs(amad) < 1.0E-20) amad = 0.0
   tamad = amad - desam + adsam

   !     write(messu,*) '  in HPERNIT:NITRXN at TAMAD'
   IF (tamad < 0.0) THEN

      !       negative storage value is unrealistic
      !       calculate that fraction of the flux that is
      !       needed to make the storage zero
      IF (abs(amad - tamad) > 1E-20) THEN
         tfrac = amad / (amad - tamad)

         !         keep the smaller fraction; the smaller fraction
         !         of the fluxes will make all the storages either zero
         !         or positive
         IF (tfrac < frac) frac = tfrac
      END IF

      !       write a warning that the adsorbed value of ammonium will
      !       be fixed up so that it does not go negative

      CALL omstd(Datim)
      CALL omsti(Lsno)
      CALL omstr(frac)
      CALL omstr(amad)
      CALL omstr(tamad)
      CALL omstr(adsam)
      CALL omstr(desam)
      chstr = Layid
      CALL omstc(i4, chstr1)
      sgrp = 3
      CALL omsg(Messu, Msgfl, sclu, sgrp, Nwcnt(4))

   END IF

   !     calculate temporary nitrate in storage
   !       set to zero if practically zero
   IF (abs(no3) < 1.0E-20) no3 = 0.0
   tno3 = no3 + nitrf - (immni + deni + utni + utnia)

   !     write(messu,*) '  in HPERNIT:NITRXN at TNO3'
   IF (tno3 < 0.0) THEN
      !       negative storage value is unrealistic
      !       calculate that fraction of the flux that is
      !       needed to make the storage zero
      !       write(messu,*) '  in HPERNIT:NITRXN:NO3,TNO3 ',NO3,TNO3
      IF (abs(no3 - tno3) > 1E-20) THEN
         tfrac = no3 / (no3 - tno3)
         !         write(messu,*) '  in HPERNIT:NITRXN:TFRAC ',TFRAC

         !         keep the smaller fraction; the smaller fraction
         !         of the fluxes will make all the storages either zero
         !         or positive
         IF (tfrac < frac) frac = tfrac
      END IF

      !       write a warning that the value of nitrate in storage will
      !       be fixed up so that it does not go negative

      CALL omstd(Datim)
      CALL omsti(Lsno)
      CALL omstr(frac)
      CALL omstr(no3)
      CALL omstr(tno3)
      CALL omstr(nitrf)
      CALL omstr(immni)
      CALL omstr(deni)
      CALL omstr(utni)
      CALL omstr(utnia)
      chstr = Layid
      CALL omstc(i4, chstr1)
      sgrp = 1
      CALL omsg(Messu, Msgfl, sclu, sgrp, Nwcnt(2))

   END IF

   !     calculate temporary solution ammonium in storage
   !       set to zero if practically zero
   IF (abs(amsu) < 1.0E-20) amsu = 0.0
   tamsu = amsu + desam + ammif - (adsam + immam + utam + utama + nitrf + amvo)

   !     write(messu,*) '  in HPERNIT:NITRXN at NUPTFG'
   IF (Nuptfg == 1) THEN
      !       set a threshold value for solution ammonium in storage
      amsulo = 0.001
      utamab = utam + utama
      IF ((tamsu <= amsulo) .AND. (utamab > 0.0)) THEN
         !         determine reduction
         amdefc = amsulo - tamsu
         IF (amdefc >= utamab) THEN
            !           shut off uptake completely
            tamsu = tamsu + utamab
            utam = 0.0
            utama = 0.0
         ELSE
            !           prorate reduction
            utamfr = amdefc / utamab
            tamsu = tamsu + (utamfr * utamab)
            utam = utam * (1.0 - utamfr)
            utama = utama * (1.0 - utamfr)
         END IF
      END IF
   END IF

   IF (tamsu < 0.0) THEN
      !       negative storage value is unrealistic
      !       write a warning that the solution value of ammonium will
      !       be fixed up so that it does not go negative
      IF (abs(amsu - tamsu) > 1E-20) THEN
         tfrac = amsu / (amsu - tamsu)

         !         keep the smaller fraction; the smaller fraction
         !         of the fluxes will make all the storages either zero
         !         or positive
         IF (tfrac < frac) frac = tfrac
      END IF

      CALL omstd(Datim)
      CALL omsti(Lsno)
      CALL omstr(frac)
      CALL omstr(amsu)
      CALL omstr(tamsu)
      CALL omstr(adsam)
      CALL omstr(desam)
      CALL omstr(ammif)
      CALL omstr(immam)
      CALL omstr(nitrf)
      CALL omstr(utam)
      CALL omstr(utama)
      CALL omstr(amvo)
      chstr = Layid
      CALL omstc(i4, chstr1)
      sgrp = 4
      CALL omsg(Messu, Msgfl, sclu, sgrp, Nwcnt(5))

   END IF

   !     calculate temporary below-ground plant n in storage
   !       set to zero if practically zero
   IF (abs(pltn) < 1.0E-20) pltn = 0.0
   tpltn = pltn + utni + utam - pretl - pretr

   !     write(messu,*) '  in HPERNIT:NITRXN at TPLTN'
   IF (tpltn < 0.0) THEN
      !       negative storage value is unrealistic
      !       calculate that fraction of the flux that is
      !       needed to make the storage zero
      IF (abs(pltn - tpltn) > 1E-20) THEN
         tfrac = pltn / (pltn - tpltn)

         !         keep the smaller fraction; the smaller fraction
         !         of the fluxes will make all the storages either zero
         !         or positive
         IF (tfrac < frac) frac = tfrac
      END IF
   END IF

   IF (frac >= 1.0) THEN
      !       no storages have gone negative; use the temporary values
      plon = tplon
      amad = tamad
      no3 = tno3
      amsu = tamsu
      pltn = tpltn
   ELSE
      !       at least one of the storages has gone negative
      !       use frac to adjust the fluxes to make all the storages
      !       zero or positive
      frac = frac * 0.9999
      adsam = adsam * frac
      desam = desam * frac
      ammif = ammif * frac
      immam = immam * frac
      utam = utam * frac
      immni = immni * frac
      utni = utni * frac
      nitrf = nitrf * frac
      deni = deni * frac
      amvo = amvo * frac
      rfon = rfon * frac
      pretl = pretl * frac
      pretr = pretr * frac
      utama = utama * frac
      utnia = utnia * frac

      !       recalculate the storages
      plon = plon - ammif + immam + immni + pretl - rfon
      amad = amad - desam + adsam
      no3 = no3 + nitrf - (immni + deni + utni + utnia)
      amsu = amsu + desam + ammif - (adsam + immam + utam + utama + nitrf + amvo)
      pltn = pltn + utam + utni - pretl - pretr

   END IF

   !     add converted organic n and plant return to refractory storage
   pron = pron + rfon + pretr

   !     partition particulate and solution fractions of organic n storages

   !     labile
   tlon = plon + slon
   IF (klon > 1.0E15) THEN
      !       infinite paritition coefficient for labile
      slon = 0.0
   ELSE
      !       partition labile
      slon = tlon / (klon + 1.0)
   END IF
   plon = tlon - slon

   !     refractory
   tron = pron + sron
   IF (kron > 1.0E15) THEN
      !       infinite paritition coefficient for labile
      sron = 0.0
   ELSE
      !       partition labile
      sron = tron / (kron + 1.0)
   END IF
   pron = tron - sron

   !       above-ground compartment simulated
   IF (Alpnfg == 1) Agpltn = Agpltn + utama + utnia

   !     calculate nitrogen fixation every interval
   nfix = 0.0
   IF ((Nuptfg == 1) .AND. (Fixnfg == 1)) THEN
      !       see if there is still unsatisfied demand for uptake
      IF ((Tmp > 4.0) .AND. (Moistm > 100.0)) THEN
         !         there is sufficient soil layer temperature (in deg c)
         !         and moisture for biochemical transformations to occur
         IF (Smst >= Wiltpt) THEN
            !           soil moisture is at or above wilting point
            utnact = utni + utam + utnia + utama
            IF (utntot > utnact) THEN
               !             still unsatisfied plant uptake demand
               nfix = utntot - utnact
               pltn = pltn + nfix * (1.0 - agutf)
               Agpltn = Agpltn + nfix * agutf
            END IF
         END IF
      END IF
   END IF

   IF (Nuptfg == 1) THEN
      !       accumulate any deficit
      Ndefc = Ndefc + Nuptg - utam - utni - utama - utnia - nfix
      !         deficit has been erased
      IF (Ndefc < 1.0E-06) Ndefc = 0.0
   END IF

   !     reassign storages to "permanent" array
   Nit(1) = plon
   Nit(2) = amad
   Nit(3) = amsu
   Nit(4) = no3
   Nit(5) = pltn
   Nit(6) = slon
   Nit(7) = pron
   Nit(8) = sron

   !     reassign fluxes to "permanent" array
   Nitrxf(1) = adsam
   Nitrxf(2) = desam
   Nitrxf(3) = ammif
   Nitrxf(4) = immam
   Nitrxf(5) = utam
   Nitrxf(6) = immni
   Nitrxf(7) = utni
   Nitrxf(8) = nitrf
   Nitrxf(9) = deni
   Nitrxf(10) = amvo
   Nitrxf(11) = rfon
   Nitrxf(12) = pretl
   Nitrxf(13) = pretr
   Nitrxf(14) = utama
   Nitrxf(15) = utnia
   Nitrxf(16) = nfix
   !     write(messu,*) 'outof HPERNIT:NITRXN'

END SUBROUTINE nitrxn
