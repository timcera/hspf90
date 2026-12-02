SUBROUTINE psnow
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         outlev => crinv2_outlev
   USE hspf_scratch_cplsn, ONLY: &
         albedo, &
         compct, &
         covind, &
         covinx, &
         delt, &
         dewtmp, &
         dryfg, &
         dull, &
         gmeltr, &
         hr, &
         hr6fg, &
         icefg, &
         kmelt, &
         kmeltm, &
         lat, &
         messu, &
         mgmelt, &
         mneghs, &
         mon, &
         mostht, &
         msgfl, &
         neght, &
         neghts, &
         pack, &
         packf, &
         packi, &
         packw, &
         packwc, &
         paktmp, &
         pdepth, &
         rdenpf, &
         skyclr, &
         snecnt, &
         snocov, &
         snopfg, &
         snotmp, &
         snowep, &
         snpm1, &
         snpm2, &
         snwcnt, &
         svp, &
         tsnow, &
         uunits, &
         vap, &
         vkmfg, &
         xlnmlt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for snow section of module perlnd or implnd

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SNOW1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(2) :: ival
   INTEGER :: n, nval, sclu, sgrp, tbno, tbsb
   REAL, DIMENSION(6) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL albed, itable, nopack, omsg, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (OUtlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION SNOW")
   END IF
   !     error/warn message cluster
   sclu = 302

   !     warning message counter initialization
   SNwcnt(1) = 0
   !     error message counter initialization
   SNecnt(1) = 0
   SNecnt(2) = 0

   !     svp of water
   SVp(1) = 1.005
   SVp(2) = 1.005
   SVp(3) = 1.005
   SVp(4) = 1.005
   SVp(5) = 1.005
   SVp(6) = 1.005
   SVp(7) = 1.005
   SVp(8) = 1.005
   SVp(9) = 1.005
   SVp(10) = 1.005
   SVp(11) = 1.01
   SVp(12) = 1.01
   SVp(13) = 1.015
   SVp(14) = 1.02
   SVp(15) = 1.03
   SVp(16) = 1.04
   SVp(17) = 1.06
   SVp(18) = 1.08
   SVp(19) = 1.1
   SVp(20) = 1.29
   SVp(21) = 1.66
   SVp(22) = 2.13
   SVp(23) = 2.74
   SVp(24) = 3.49
   SVp(25) = 4.40
   SVp(26) = 5.55
   SVp(27) = 6.87
   SVp(28) = 8.36
   SVp(29) = 10.1
   SVp(30) = 12.2
   SVp(31) = 14.6
   SVp(32) = 17.5
   SVp(33) = 20.9
   SVp(34) = 24.8
   SVp(35) = 29.3
   SVp(36) = 34.6
   SVp(37) = 40.7
   SVp(38) = 47.7
   SVp(39) = 55.7
   SVp(40) = 64.9

   !     initialize other variables
   DRyfg = 1

   IF (HR >= 7) THEN
      HR6fg = 0
   ELSE
      HR6fg = 1
   END IF

   !     process values in table - type iceflag
   tbno = 6
   tbsb = 1
   nval = 1
   CALL itable(tbno, tbsb, nval, UUnits, ival)

   ICefg = ival(1)

   IF (ICefg == 1 .AND. DElt > 360) THEN
      !       error - snow simulation cannot function properly with delt> 360
      !               if ice flag is on
      sgrp = 3
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   !     process values in table - type snow-flags
   tbno = 7
   tbsb = 1
   nval = 2
   CALL itable(tbno, tbsb, nval, UUnits, ival)
   SNopfg = ival(1)
   VKmfg = ival(2)

   !     process values in table - type snow-parm1
   tbno = 8
   tbsb = 1
   nval = 7
   CALL rtable(tbno, tbsb, nval, UUnits, SNpm1)
   KMelt = KMelt * DElt / 1440.0

   !     process values in table-type snow-parm2
   tbno = 9
   tbsb = 1
   nval = 6
   CALL rtable(tbno, tbsb, nval, UUnits, SNpm2)

   !     convert to internal units
   MGmelt = MGmelt * DElt / 1440.0

   IF (VKmfg == 1) THEN
      !       get monthly values of kmelt - table-type mon-melt-fac
      tbno = 10
      tbsb = 1
      nval = 12
      CALL rtable(tbno, tbsb, nval, UUnits, KMeltm)
      DO n = 1, 12
         KMeltm(n) = KMeltm(n) * DElt / 1440.0
      END DO
   END IF

   !     process values in table-type snow-init1
   tbno = 11
   tbsb = 1
   nval = 6
   CALL rtable(tbno, tbsb, nval, UUnits, rval)

   PAckf = (rval(1) + rval(2))
   PAcki = rval(2)
   PAckw = rval(3)
   RDenpf = rval(4)
   DUll = rval(5)
   PAktmp = rval(6)
   PAck = PAckf + PAckw

   !     process values in snow-init2
   tbno = 12
   tbsb = 1
   nval = 3
   CALL rtable(tbno, tbsb, nval, UUnits, rval)

   COvinx = rval(1)
   XLnmlt = rval(2)
   SKyclr = rval(3)

   IF ((abs(PAck)) <= 1.0E-5) THEN
      !       set state variables to values for no pack
      CALL nopack(SNopfg, COvind, HR6fg, PAckf, PAcki, PAckw, PAck, PDepth, RDenpf, COvinx, &
            & SNocov, DUll, ALbedo, XLnmlt, MNeghs, PAktmp, NEghts, PAckwc, NEght, GMeltr, &
            & COmpct, SNowep, MOstht, VAp)
   ELSE
      !       if (covinx.eq.0.0) covinx= 0.1*covind
      IF ((abs(COvinx)) <= 1.0E-5) COvinx = 0.1 * COvind
      !       calculate derived variables
      PDepth = PAckf / RDenpf
      IF (PAckf < COvinx) THEN
         SNocov = PAckf / COvinx
      ELSE
         SNocov = 1.0
      END IF

      !         initialize albedo
      IF (SNopfg == 0) CALL albed(MOn, LAt, DUll, ALbedo)

      !       initialize neghts based on initial pack temperature and storage
      NEghts = (32.0 - PAktmp) * 0.00695 * PAckf
   END IF

   !     initialize snotmp - this will remain a constant if snopfg=1
   SNotmp = TSnow

   IF (SNopfg == 1) THEN
      !       set dummy values for unused variables
      DUll = -1.0E30
      ALbedo = -1.0E30
      SNowep = -1.0E30
      VAp = -1.0E30
      SKyclr = -1.0E30
      !       also dummy dewtemp in case not used
      DEwtmp = -1.0E30
   END IF

   IF (OUtlev > 1) THEN
      !       finished processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION SNOW")
   END IF

END SUBROUTINE psnow


SUBROUTINE snow(Optyp)
   USE hspf_scratch_cplsn, ONLY: &
         airtfg, &
         airtfp, &
         airtmp, &
         albedo, &
         ccfact, &
         ccfp, &
         compct, &
         covind, &
         covinx, &
         datim, &
         day, &
         dayfg, &
         delt, &
         delt60, &
         dewtmp, &
         dryfg, &
         dtgfp, &
         dtmpg, &
         dull, &
         gmeltr, &
         hr, &
         hr6fg, &
         hrfg, &
         icefg, &
         iregfg, &
         ivl1, &
         kmelt, &
         kmeltm, &
         lat, &
         lsno, &
         melev, &
         melt, &
         messu, &
         mgmelt, &
         mneghs, &
         mon, &
         mostht, &
         msgfl, &
         mwater, &
         ndays, &
         neght, &
         neghts, &
         nxtmon, &
         pack, &
         packf, &
         packi, &
         packw, &
         packwc, &
         pakdif, &
         pakin, &
         paktmp, &
         pdepth, &
         prain, &
         prec, &
         precfp, &
         rainf, &
         rainfg, &
         rdcsn, &
         rdenpf, &
         rdnsn, &
         shade, &
         skyclr, &
         snecnt, &
         snocov, &
         snoevp, &
         snoffg, &
         snopfg, &
         snotmp, &
         snowcf, &
         snowe, &
         snowep, &
         snowf, &
         solrad, &
         solrfp, &
         svp, &
         tbase, &
         tsnow, &
         vap, &
         vkmfg, &
         winmfp, &
         winmov, &
         wyield, &
         xlnmlt
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the accumulation and melting of snow and ice,
   !     and retention and release of liquid water.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(6), INTENT(IN) :: Optyp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPTYP  - operation type ("PERLND" or "IMPLND")

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SNOW2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: msecnm, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ecnt1, flgval, reqfg, sclu, sgrp
   CHARACTER(6) :: opfgnm, tsnam
   REAL :: rnfrz, rnsht, sumht

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA secnam, msecnm/"SNOW  ", "ATEMP "/

   !  + + + EXTERNALS + + +
   EXTERNAL compac, cooler, degday, effprc, gmelt, hexchr, hreqts, icing, liquid, melter, meteor, &
         & nopack, omsg, omstd, omsti, omstr, snowev, warmup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 302
   !     get input time series
   !thj      PREC= PAD(PRECFP + IVL1)
   reqfg = 2
   tsnam = "PREC  "
   CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, Optyp, LSno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, PRec)

   IF (AIrtfg == 0) THEN
      !       if air temperature is an input series, not from atemp
      !thj        AIRTMP= PAD(AIRTFP + IVL1)
      reqfg = 3
      tsnam = "AIRTMP"
      CALL hreqts(AIrtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, Optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AIrtmp)
   END IF

   IF (SNopfg == 0) THEN
      !       dewpoint is input - required for energy balance
      !thj        DTMPG= PAD(DTGFP + IVL1)
      reqfg = 4
      tsnam = "DTMPG "
      opfgnm = "SNOPFG"
      flgval = 0
      CALL hreqts(DTgfp, IVl1, reqfg, MEssu, MSgfl, DAtim, Optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, DTmpg)
   ELSE IF (DTgfp >= 1) THEN
      !       dewpoint is input - optional for degree-day
      DTmpg = PAd(DTgfp + IVl1)
   ELSE
      !       dewpoint is not input - use dummy value
      DTmpg = -999.0
   END IF

   IF (SNopfg == 0) THEN
      !       wind and solar radiation are required for energy balance
      !thj        WINMOV= PAD(WINMFP + IVL1)
      !thj        SOLRAD= PAD(SOLRFP + IVL1)
      reqfg = 4
      opfgnm = "SNOPFG"
      flgval = 0
      tsnam = "WINMOV"
      CALL hreqts(WInmfp, IVl1, reqfg, MEssu, MSgfl, DAtim, Optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, WInmov)
      tsnam = "SOLRAD"
      CALL hreqts(SOlrfp, IVl1, reqfg, MEssu, MSgfl, DAtim, Optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, SOlrad)
   END IF

   !     estimate meteorological conditions

   CALL meteor(SNopfg, PRec, HRfg, AIrtmp, TSnow, DTmpg, SNowcf, RDcsn, DElt, CCfp, IVl1, SNotmp, &
         & DRyfg, SKyclr, DEwtmp, SNoffg, SNowf, RAinfg, RAinf, RDnsn)

   !     do the pack simulation if a pack already exists
   !     or if it is snowing

   IF (PAckf > 0.0 .OR. SNoffg == 1) THEN
      !       there is a snowpack or it is snowing,
      !       simulate snow accumulation and melt
      IF ((abs(PAckf)) <= 0.0) THEN
         !         a pack is just starting to accumulate
         !         initialize variables
         !         iregfg is set on to trigger intermittent calculations
         IRegfg = 1
         !           dull was previously undefined
         IF (SNopfg == 0) DUll = 0.0
         !         iregfg governs intermittently performed calculations
      ELSE IF (HRfg/=0) THEN
         IRegfg = 1
      ELSE
         IRegfg = 0
      END IF

      !       start the calculations by simulating the effect of precipitation
      !       on the pack

      CALL effprc(SNopfg, SNoffg, SNowf, RAinfg, RAinf, RDnsn, COvind, DElt60, SNocov, COvinx, &
            & PAckf, PDepth, DUll, PRain)

      !       simulate compaction of the pack

      CALL compac(IRegfg, DElt60, PAckf, PDepth, COmpct)

      ecnt1 = SNecnt(1)

      IF (SNopfg == 0) THEN
         !         estimate vapor pressures and rate of evaporation from snow

         CALL snowev(IRegfg, SVp, DEwtmp, AIrtmp, SNocov, SNoevp, WInmov, LSno, MEssu, MSgfl, &
               & DAtim, SNowep, PAckf, PDepth, PAcki, ecnt1, SNowe, VAp)
      ELSE
         !         evaporation subsumed under other parameters
         SNowe = 0.0
      END IF

      !       estimate the rate of heat exchange, except for contributions
      !       from groundmelt and rain  - this is done intermittently

      IF (IRegfg/=0) THEN
         IF (SNopfg == 0) THEN
            !           energy balance approach
            CALL hexchr(CCfact, WInmov, VAp, AIrtmp, MElev, MOn, LAt, DUll, SOlrad, SHade, DElt60, &
                  & SKyclr, MOstht, ALbedo)
         ELSE
            !           degree-day approach
            CALL degday(AIrtmp, TBase, DAyfg, VKmfg, KMeltm, MOn, DAy, NXtmon, NDays, KMelt, &
                  & MOstht)
         END IF
      END IF

      !       find sensible heat available from rain -- done
      !       every interval

      IF (RAinf > 0.0) THEN
         rnsht = (AIrtmp - 32.0) * RAinf / 144.0
      ELSE
         rnsht = 0.0
      END IF

      !       sum the heat components calculated so far and correct for
      !       incomplete areal snowcover, if necessary - units are
      !       inches of water with equivalent latent heat/ivl -- done
      !       every interval

      sumht = MOstht + rnsht
      IF (SNocov < 1.0) sumht = sumht * SNocov

      !       simulate the heating or cooling of the pack

      !       find the current temperature of the pack (paktmp)

      IF ((abs(NEghts)) <= 0.0) THEN
         PAktmp = 32.0
      ELSE
         PAktmp = 32.0 - NEghts / (0.00695 * PAckf)
      END IF

      !       when heat transfer (sumht) is negative,
      !       simulate loss of heat from the pack

      CALL cooler(IRegfg, AIrtmp, PAckf, PAktmp, DElt60, sumht, MNeghs, NEght, NEghts)

      !       when sumht is positive, use some or all of it and
      !       latent heat of rain to warm the pack towards 32 deg f
      IF (NEghts > 0.0) THEN
         !         there is negative heat storage in the pack,
         !         so it can be warmed up
         CALL warmup(PRain, sumht, NEghts, PDepth, PAckf, rnfrz)
      ELSE
         !         pack cannot be warmed up, so no rain can freeze
         rnfrz = 0.0
      END IF

      !       when there is still unused heat, melt some of the pack
      CALL melter(sumht, PAckf, PAcki, PDepth, MElt)

      !       handle liquid water

      CALL liquid(IRegfg, PDepth, MWater, PAckf, MElt, PRain, rnfrz, DElt60, PAckw, PAckwc, &
            & WYield)

      !         simulate the effects of frozen ground
      IF (ICefg/=0) CALL icing(HR, SNocov, AIrtmp, HR6fg, XLnmlt, WYield, PAckf, PAcki, PDepth)

      !       the component of ice in the pack cannot exceed the
      !       total frozen contents

      IF (PAcki > PAckf) THEN
         !         this condition should never occur.  after the code
         !         has shaken down, remove the test from the module
         !         ice content of pack exceeds total content of pack.
         CALL omstd(DAtim)
         CALL omsti(LSno)
         CALL omstr(PAckf)
         CALL omstr(PAcki)
         sgrp = 1
         CALL omsg(MEssu, MSgfl, sclu, sgrp, SNecnt(2))
      END IF

      !       simulate ground melt

      CALL gmelt(IRegfg, PAktmp, MGmelt, PAckf, WYield, PAckw, PDepth, PAcki, GMeltr, NEghts)

      !       final exercises

      IF (PAckf > 0.005) THEN
         !         total storage in the pack
         PAck = PAckf + PAckw
         !         find relative density of the pack
         RDenpf = PAckf / PDepth

         IF ((abs(NEghts)) <= 0.0) THEN
            PAktmp = 32.0
         ELSE
            PAktmp = 32.0 - NEghts / (0.00695 * PAckf)
         END IF

         IF (PAckf < COvinx) THEN
            SNocov = PAckf / COvinx
         ELSE
            SNocov = 1.0
         END IF
      ELSE
         !         assume pack is gone.
         MElt = MElt + PAckf
         WYield = WYield + PAckf + PAckw
         CALL nopack(SNopfg, COvind, HR6fg, PAckf, PAcki, PAckw, PAck, PDepth, RDenpf, COvinx, &
               & SNocov, DUll, ALbedo, XLnmlt, MNeghs, PAktmp, NEghts, PAckwc, NEght, GMeltr, &
               & COmpct, SNowep, MOstht, VAp)
      END IF
   ELSE
      !       there is no snow or pack
      PRain = 0.0
      SNowe = 0.0
      WYield = 0.0
      MElt = 0.0
   END IF

   !     total moisture supplied to the pack
   PAkin = SNowf + PRain

   !     net moisture change in the pack
   PAkdif = PAkin - (SNowe + WYield)

END SUBROUTINE snow


SUBROUTINE compac(Iregfg, Delt60, Packf, Pdepth, Compct)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate compaction of the pack.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iregfg
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Packf
   REAL, INTENT(INOUT) :: Pdepth
   REAL, INTENT(INOUT) :: Compct

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IREGFG - irreqular calc needed flag
   !     DELT60 - simulation time interval in hours
   !     PACKF  - content of snowpack
   !     PDEPTH - ???
   !     COMPCT - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: rdenpf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     recalculation of the rate of compaction is done each hour,
   !     as long as a pack exists
   IF (Iregfg == 1) THEN
      !       find rate of change of depth
      rdenpf = Packf / Pdepth
      IF (rdenpf < 0.55) THEN
         Compct = 1.0 - (0.00002 * Delt60 * Pdepth * (0.55 - rdenpf))
      ELSE
         Compct = 1.0
      END IF
   END IF

   !     compact the pack - done each interval
   !       no further compaction
   IF (Compct < 1.0) Pdepth = Pdepth * Compct

END SUBROUTINE compac


SUBROUTINE cooler(Iregfg, Airtmp, Packf, Paktmp, Delt60, Sumht, Mneghs, Neght, Neghts)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate loss of heat from the pack.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iregfg
   REAL, INTENT(IN) :: Airtmp
   REAL, INTENT(IN) :: Packf
   REAL, INTENT(IN) :: Paktmp
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(INOUT) :: Sumht
   REAL, INTENT(INOUT) :: Mneghs
   REAL, INTENT(INOUT) :: Neght
   REAL, INTENT(INOUT) :: Neghts

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IREGFG - irreqular calc needed flag
   !     AIRTMP - ???
   !     PACKF  - content of snowpack
   !     PAKTMP - ???
   !     DELT60 - simulation time interval in hours
   !     SUMHT  - ???
   !     MNEGHS - ???
   !     NEGHT  - ???
   !     NEGHTS - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: reltmp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set maximum negative heat storage - done irregularly
   !     units in inches of water with equiv latent heat
   IF (Iregfg == 1) THEN
      reltmp = Airtmp - 32.0
      IF (reltmp > 0.0) THEN
         Mneghs = 0.0
      ELSE
         Mneghs = 0.00695 * (Packf / 2.0) * (-reltmp)
      END IF

      !       find rate of increase of negative heat storage - in/ivl
      IF (Paktmp > Airtmp) THEN
         Neght = 0.0007 * (Paktmp - Airtmp) * Delt60
      ELSE
         Neght = 0.0
      END IF
   END IF

   !     cool the pack if it is warmer than the air -
   !     done every interval
   IF (Sumht < 0.0) THEN
      IF (Paktmp > Airtmp) THEN
         Neghts = Neghts + Neght
         IF (Neghts > Mneghs) Neghts = Mneghs
      END IF

      !       assume heat loss has been accounted for. sumht is
      !       set to zero to ensure that later subroutines function
      !       correctly
      Sumht = 0.0
   END IF

END SUBROUTINE cooler


SUBROUTINE effprc(Snopfg, Snoffg, Snowf, Rainfg, Rainf, Rdnsn, Covind, Delt60, Snocov, Covinx, &
      & Packf, Pdepth, Dull, Prain)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine the effect of precipitation on the pack.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Snopfg
   INTEGER, INTENT(IN) :: Snoffg
   REAL, INTENT(IN) :: Snowf
   INTEGER, INTENT(IN) :: Rainfg
   REAL, INTENT(IN) :: Rainf
   REAL, INTENT(IN) :: Rdnsn
   REAL, INTENT(IN) :: Covind
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Snocov
   REAL, INTENT(INOUT) :: Covinx
   REAL, INTENT(INOUT) :: Packf
   REAL, INTENT(INOUT) :: Pdepth
   REAL, INTENT(INOUT) :: Dull
   REAL, INTENT(OUT) :: Prain

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SNOPFG - flag indicating whether to use energy balance (0) or
   !              degree-days (1)
   !     SNOFFG - snowing flag - 1:yes
   !     SNOWF  - ???
   !     RAINFG - raining flag - 1:yes
   !     RAINF  - ???
   !     RDNSN  - ???
   !     COVIND - ???
   !     DELT60 - simulation time interval in hours
   !     SNOCOV - ???
   !     COVINX - ???
   !     PACKF  - content of snowpack
   !     PDEPTH - ???
   !     DULL   - ???
   !     PRAIN  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dummy

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Snoffg == 1) THEN
      !       it is snowing - add to the pack and find new depth
      Packf = Packf + Snowf
      Pdepth = Pdepth + Snowf / Rdnsn
      !       adjust the current value of packf required to ensure
      !       complete areal cover (covinx)
      IF (Packf > Covinx) THEN
         IF (Packf > Covind) THEN
            !           packf is more than the maximum needed to ensure
            !           complete snow cover of the land segment
            Covinx = Covind
         ELSE
            Covinx = Packf
         END IF
      END IF

      IF (Snopfg == 0) THEN
         !         adjust the dullness index for snowpack -
         !         used later to estimate albedo
         dummy = 1000.0 * Snowf
         IF (dummy >= Dull) THEN
            Dull = 0.0
         ELSE
            Dull = Dull - dummy
         END IF
      END IF

      !       rain entering pack
      Prain = 0.0
      !       it is not snowing
   ELSE IF (Rainfg == 1) THEN
      !         it is raining - find out how much rain actually
      !         enters the pack
      Prain = Rainf * Snocov
   ELSE
      Prain = 0.0

   END IF

   IF (Snopfg == 0) THEN
      !       augment the dullness index
      !         surface can get duller
      !         no further dulling of the pack
      IF (Dull < 800.0) Dull = Dull + Delt60
   END IF

END SUBROUTINE effprc


SUBROUTINE gmelt(Iregfg, Paktmp, Mgmelt, Packf, Wyield, Packw, Pdepth, Packi, Gmeltr, Neghts)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Melt the pack using heat from the ground.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iregfg
   REAL, INTENT(IN) :: Paktmp
   REAL, INTENT(IN) :: Mgmelt
   REAL, INTENT(INOUT) :: Packf
   REAL, INTENT(INOUT) :: Wyield
   REAL, INTENT(INOUT) :: Packw
   REAL, INTENT(INOUT) :: Pdepth
   REAL, INTENT(INOUT) :: Packi
   REAL, INTENT(INOUT) :: Gmeltr
   REAL, INTENT(INOUT) :: Neghts

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IREGFG - irreqular calc needed flag
   !     PAKTMP - ???
   !     MGMELT - ???
   !     PACKF  - content of snowpack
   !     WYIELD - ???
   !     PACKW  - ???
   !     PDEPTH - ???
   !     PACKI  - ???
   !     GMELTR - ???
   !     NEGHTS - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dummy

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Iregfg == 1) THEN
      !       estimate the capacity for ground melt - depends on the
      !       temperature of the pack
      IF (Paktmp >= 32.0) THEN
         Gmeltr = Mgmelt
      ELSE IF (Paktmp > 5.0) THEN
         Gmeltr = Mgmelt * (1.0 - 0.03 * (32.0 - Paktmp))
      ELSE
         !           ground melt is at its minimum value if paktmp is <= 5 deg f
         Gmeltr = 0.19 * Mgmelt
      END IF
      !       ground melt rate is unchanged
   END IF

   !     melt the pack
   IF (Packf <= Gmeltr) THEN
      !       the whole pack will melt
      Wyield = Wyield + Packf + Packw
      Packf = 0.0
      Packi = 0.0
      Packw = 0.0
      Pdepth = 0.0
      Neghts = 0.0
   ELSE
      !       part of the pack will melt
      Packw = Packw + Gmeltr
      !       update depth, negative heat storage, and water equivalent
      !       of the frozen pack to account for ground melt
      dummy = 1.0 - Gmeltr / Packf
      Pdepth = Pdepth * dummy
      Neghts = Neghts * dummy
      Packf = Packf - Gmeltr
      !       ground melt takes ice storage first
      IF (Packi > Gmeltr) THEN
         Packi = Packi - Gmeltr
      ELSE
         Packi = 0.0
      END IF
   END IF

END SUBROUTINE gmelt


SUBROUTINE hexchr(Ccfact, Winmov, Vap, Airtmp, Melev, Mon, Lat, Dull, Solrad, Shade, Delt60, &
      & Skyclr, Mostht, Albedo)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate rate of heat exchange (except components supplied
   !     by ground melt and rain heat).  Units are inches of water
   !     with equivalent latent heat/ivl.  At this stage we act as though
   !     snow covers the entire segment.  Correction for areal
   !     extent of snow cover is done later.  These calculations are
   !     done intermittently.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Ccfact
   REAL, INTENT(IN) :: Winmov
   REAL, INTENT(IN) :: Vap
   REAL, INTENT(IN) :: Airtmp
   REAL, INTENT(IN) :: Melev
   INTEGER, INTENT(IN) :: Mon
   REAL, INTENT(IN) :: Lat
   REAL, INTENT(IN) :: Dull
   REAL, INTENT(IN) :: Solrad
   REAL, INTENT(IN) :: Shade
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(IN) :: Skyclr
   REAL, INTENT(OUT) :: Mostht
   REAL, INTENT(INOUT) :: Albedo

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CCFACT - ???
   !     WINMOV - ???
   !     VAP    - ???
   !     AIRTMP - ???
   !     MELEV  - ???
   !     MON    - calendar month
   !     LAT    - ???
   !     DULL   - ???
   !     SOLRAD - ???
   !     SHADE  - ???
   !     DELT60 - simulation time interval in hours
   !     SKYCLR - ???
   !     MOSTHT - ???
   !     ALBEDO - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: condht, convht, dummy, factr, long, radht, reltmp, short

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL albed

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Calculate factor used below, from wind data and from
   !     adjustment parameter for field conditions
   factr = Ccfact * 0.00026 * Winmov

   !     heat supplied by condensation
   IF (Vap > 6.108) THEN
      !       air is moist enough to condense
      dummy = 8.59 * (Vap - 6.108)
      condht = dummy * factr
   ELSE
      condht = 0.0
   END IF

   !     heat supplied by convection
   IF (Airtmp > 32.0) THEN
      !       convection heating can occur
      dummy = (Airtmp - 32.0) * (1.0 - 0.3 * Melev / 10000.0)
      convht = dummy * factr
   ELSE
      convht = 0.0
   END IF

   !     find albedo based on dullness index
   CALL albed(Mon, Lat, Dull, Albedo)

   !     heat supplied by shortwave radiation
   !     estimate shortwave energy - langleys/ivl
   short = Solrad * (1.0 - Albedo) * (1.0 - Shade)

   !     estimate longwave energy - langleys/ivl
   reltmp = Airtmp - 32.0
   IF (reltmp > 0.0) THEN
      long = (Shade * 0.26 * reltmp + (1.0 - Shade) * (0.2 * reltmp - 6.6)) * Delt60
   ELSE
      long = (Shade * 0.20 * reltmp + (1.0 - Shade) * (0.17 * reltmp - 6.6)) * Delt60
   END IF

   !     reduce longwave radiation to account for back radiation
   !     from clouds, if net heat transfer was outwards from pack
   IF (long < 0.0) long = long * Skyclr

   !     find total radiative heat transfer and convert to units:
   !     inches water equiv latent heat
   radht = (short + long) / 203.2
   !     mostht is the total heat available, except for
   !     rain and ground heat
   Mostht = radht + convht + condht

END SUBROUTINE hexchr


SUBROUTINE icing(Hr, Snocov, Airtmp, Hr6fg, Xlnmlt, Wyield, Packf, Packi, Pdepth)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the occurrence of frozen ground - ice (PACKI) is regarded
   !     as part of the pack.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Hr
   REAL, INTENT(IN) :: Snocov
   REAL, INTENT(IN) :: Airtmp
   INTEGER, INTENT(INOUT) :: Hr6fg
   REAL, INTENT(INOUT) :: Xlnmlt
   REAL, INTENT(INOUT) :: Wyield
   REAL, INTENT(INOUT) :: Packf
   REAL, INTENT(INOUT) :: Packi
   REAL, INTENT(INOUT) :: Pdepth

   !  + + + ARGUMENT DEFINITIONS + + +
   !     HR     - ???
   !     SNOCOV - ???
   !     AIRTMP - ???
   !     HR6FG  - ???
   !     XLNMLT - ???
   !     WYIELD - ???
   !     PACKF  - content of snowpack
   !     PACKI  - ???
   !     PDEPTH - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: freeze, reltmp, xlnem

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     once per day, at approx 6 AM, update the possible increment
   !     to frozen ground
   IF (Hr < 7) THEN
      !       set the flag so that the freezing capacity will be updated
      !       next time 6 am is passed
      Hr6fg = 1
   ELSE IF (Hr6fg/=0) THEN
      !         update the possible increment
      IF (Snocov < 1.0) THEN
         !           land segment is not completely covered, so
         !           the water freezing capacity can increase
         reltmp = Airtmp - 32.0
         !           compute new potential increment to ice storage
         xlnem = -reltmp * 0.01

         !           use the larger value --  only a positive value will
         !           mean that there is capacity
         IF (xlnem > Xlnmlt) Xlnmlt = xlnem
         !           completely covered ground will keep the current value
         !           for freezing capacity - no further increment
      END IF

      Hr6fg = 0
   END IF

   !     check whether any water yielded by the pack is to be frozen
   !     in this interval
   IF (Wyield > 0.0 .AND. Xlnmlt > 0.0) THEN
      !       water is available and there is some remaining freezing
      !       capacity
      IF (Wyield < Xlnmlt) THEN
         !         all water available will be frozen
         freeze = Wyield
         !         reduce remaining freezing capacity
         Xlnmlt = Xlnmlt - Wyield
         Wyield = 0.0
      ELSE
         !         some of the yield will be frozen
         freeze = Xlnmlt
         Wyield = Wyield - Xlnmlt
         !         freezing capacity is exhausted
         Xlnmlt = 0.0
      END IF

      !       update the pack
      Packf = Packf + freeze
      Packi = Packi + freeze
      !       assume ice has relative density= 1
      Pdepth = Pdepth + freeze
   END IF

END SUBROUTINE icing


SUBROUTINE liquid(Iregfg, Pdepth, Mwater, Packf, Melt, Prain, Rnfrz, Delt60, Packw, Packwc, &
      & Wyield)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle liquid water in the pack.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iregfg
   REAL, INTENT(IN) :: Pdepth
   REAL, INTENT(IN) :: Mwater
   REAL, INTENT(IN) :: Packf
   REAL, INTENT(IN) :: Melt
   REAL, INTENT(IN) :: Prain
   REAL, INTENT(IN) :: Rnfrz
   REAL, INTENT(IN) :: Delt60
   REAL, INTENT(INOUT) :: Packw
   REAL, INTENT(INOUT) :: Packwc
   REAL, INTENT(OUT) :: Wyield

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IREGFG - irreqular calc needed flag
   !     PDEPTH - ???
   !     MWATER - ???
   !     PACKF  - content of snowpack
   !     MELT   - ???
   !     PRAIN  - ???
   !     RNFRZ  - ???
   !     DELT60 - simulation time interval in hours
   !     PACKW  - ???
   !     PACKWC - ???
   !     WYIELD - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dummy, mpws, pwsupy, rdenpf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Iregfg == 1) THEN
      !       compute the liquid water holding capacity (packwc) of the
      !       pack - units are in inches of water equivalent
      IF (Packf > 0.0) THEN
         !         first find the relative density of the
         !         frozen contents of the pack
         rdenpf = Packf / Pdepth
         IF (rdenpf <= 0.6) THEN
            !           liquid water holding capacity is at its maximum
            Packwc = Mwater
         ELSE
            !           determine the less than maximum water holding capacity
            dummy = 3.0 - 3.33 * rdenpf
            IF (dummy >= 0.0) THEN
               Packwc = Mwater * dummy
            ELSE
               Packwc = 0.0
            END IF
         END IF
      END IF
   END IF

   !     compare available liquid water with storage capacity of pack

   !     find the available water
   pwsupy = Packw + Melt + Prain - Rnfrz
   !     compute the storage capacity - units are inches
   mpws = Packwc * Packf
   IF ((pwsupy - mpws) > (0.01 * Delt60)) THEN
      !       supply exceeds storage capacity by more than tolerance, so
      !       water is yielded and the liquid water is held at capacity
      Wyield = pwsupy - mpws
      Packw = mpws
   ELSE
      !       liquid water supply does not exceed capacity by more than
      !       tolerance, so there is no moisture leaving the pack
      Packw = pwsupy
      Wyield = 0.0
   END IF

END SUBROUTINE liquid


SUBROUTINE melter(Sumht, Packf, Packi, Pdepth, Melt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Use any remainder of SUMHT to melt the pack.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Sumht
   REAL, INTENT(INOUT) :: Packf
   REAL, INTENT(INOUT) :: Packi
   REAL, INTENT(INOUT) :: Pdepth
   REAL, INTENT(INOUT) :: Melt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SUMHT  - ???
   !     PACKF  - content of snowpack
   !     PACKI  - ???
   !     PDEPTH - ???
   !     MELT   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Sumht >= Packf) THEN
      !       there is enough to melt the whole pack
      Melt = Packf
      Packf = 0.0
      Pdepth = 0.0
      Packi = 0.0
   ELSE IF (Sumht > 0.0) THEN
      !         can melt part of the pack
      Melt = Sumht
      Pdepth = Pdepth * (1.0 - Melt / Packf)
      Packf = Packf - Melt
      !         ice is melted after snow has gone
      IF (Packi > Packf) Packi = Packf
   ELSE
      !         no melting
      Melt = 0.0

   END IF

END SUBROUTINE melter


SUBROUTINE meteor(Snopfg, Prec, Hrfg, Airtmp, Tsnow, Dtmpg, Snowcf, Rdcsn, Delt, Ccfp, Ivl1, &
      & Snotmp, Dryfg, Skyclr, Dewtmp, Snoffg, Snowf, Rainfg, Rainf, Rdnsn)
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate meteorological conditions.
   !     air temp has been done in module section atemp.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Snopfg
   REAL, INTENT(IN) :: Prec
   INTEGER, INTENT(IN) :: Hrfg
   REAL, INTENT(IN) :: Airtmp
   REAL, INTENT(IN) :: Tsnow
   REAL, INTENT(IN) :: Dtmpg
   REAL, INTENT(IN) :: Snowcf
   REAL, INTENT(IN) :: Rdcsn
   REAL, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Ccfp
   INTEGER, INTENT(IN) :: Ivl1
   REAL, INTENT(INOUT) :: Snotmp
   INTEGER, INTENT(INOUT) :: Dryfg
   REAL, INTENT(INOUT) :: Skyclr
   REAL, INTENT(INOUT) :: Dewtmp
   INTEGER, INTENT(OUT) :: Snoffg
   REAL, INTENT(OUT) :: Snowf
   INTEGER, INTENT(OUT) :: Rainfg
   REAL, INTENT(OUT) :: Rainf
   REAL, INTENT(OUT) :: Rdnsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SNOPFG - flag indicating whether to use energy balance (0) or
   !              degree-days (1)
   !     PREC   - ???
   !     HRFG   - ???
   !     AIRTMP - ???
   !     TSNOW  - ???
   !     DTMPG  - ???
   !     SNOWCF - ???
   !     RDCSN  - ???
   !     DELT   - simulation time interval in minutes
   !     CCFP   - ???
   !     IVL1   - ???
   !     SNOTMP - ???
   !     DRYFG  - ???
   !     SKYCLR - ???
   !     DEWTMP - ???
   !     SNOFFG - snowing flag - 1:yes
   !     SNOWF  - ???
   !     RAINFG - raining flag - 1:yes
   !     RAINF  - ???
   !     RDNSN  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dtsnow
   INTEGER :: fprfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     determine whether this is the first interval with precipitation
   !     after a dry period
   IF (Prec <= 0.0) THEN
      !       there is no precipitation
      Dryfg = 1
      fprfg = 0
      !       there is precipitation
   ELSE IF (Dryfg/=0) THEN
      !         this is the first interval with precipitation after
      !         one or more with none
      fprfg = 1
      Dryfg = 0
   ELSE
      !         this is not the first precipitation interval
      fprfg = 0
   END IF

   IF ((Dtmpg > -990.0) .AND. (Hrfg/=0)) THEN
      !       it is time to estimate the dewpoint
      IF (Prec > 0.0 .AND. Airtmp > Tsnow) THEN
         !         adjust the dewpoint since it will not be meaningful
         !         when used in the equation if higher than air temperature
         Dewtmp = Airtmp
      ELSE IF (Dtmpg > Airtmp) THEN
         !           adjust dewpoint since it cannot be higher than air temp
         Dewtmp = Airtmp
      ELSE
         !           gage dewpoint is ok
         Dewtmp = Dtmpg
      END IF
   END IF

   !     find the temperature which divides snow from rain, and compute
   !     the quantity of snow or rain fall
   IF (Prec > 0.0) THEN
      !       there is precipitation
      IF (Dtmpg >= -990.0) THEN
         !         dewpoint is input - correct for humidity
         IF (Hrfg/=0 .OR. fprfg/=0) THEN
            !           compute the air temperature below which precipitation
            !           will be snow (snotmp)
            !           account for the effect of humidity on snowfall temperature
            dtsnow = (Airtmp - Dewtmp) * (0.12 + 0.008 * Airtmp)
            !           restrict increase to 1 deg f
            IF (dtsnow < 1.0) THEN
               Snotmp = Tsnow + dtsnow
            ELSE
               Snotmp = Tsnow + 1.0
            END IF
         END IF
      END IF

      !         there is maximum cloud cover
      IF (Snopfg == 0) Skyclr = 0.15

      IF (Airtmp < Snotmp) THEN
         !         it is snowing
         Snoffg = 1
         Snowf = Snowcf * Prec
         Rainf = 0.0
         Rainfg = 0
         IF (Hrfg/=0 .OR. fprfg/=0) THEN
            !           estimate the relative density of the new snow
            IF (Airtmp > 0.0) THEN
               !             adjust
               Rdnsn = Rdcsn + (Airtmp / 100.0)**2
            ELSE
               !             use value for really cold snow
               Rdnsn = Rdcsn
            END IF
         END IF
      ELSE
         !         it is raining
         Rainfg = 1
         Rainf = Prec
         Snoffg = 0
         Snowf = 0.0
      END IF
   ELSE
      !       it is clear, or clearing
      Rainf = 0.0
      Rainfg = 0
      Snoffg = 0
      Snowf = 0.0
      IF (Snopfg == 0) THEN
         !         account for sky clearing
         IF (Skyclr < 1.0) THEN
            Skyclr = Skyclr + (0.0004 * Delt)
            IF (Skyclr > 1.0) Skyclr = 1.0
         END IF
      END IF
   END IF

   IF (Snopfg == 0) THEN
      !       use cloud cover time series if available
      IF (Ccfp >= 0) THEN
         Skyclr = 1.0 - (PAd(Ccfp + Ivl1) / 10.0)
         IF (Skyclr < 0.15) Skyclr = 0.15
      END IF
   END IF

END SUBROUTINE meteor


SUBROUTINE nopack(Snopfg, Covind, Hr6fg, Packf, Packi, Packw, Pack, Pdepth, Rdenpf, Covinx, &
      & Snocov, Dull, Albedo, Xlnmlt, Mneghs, Paktmp, Neghts, Packwc, Neght, Gmeltr, &
      & Compct, Snowep, Mostht, Vap)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset state variables when snowpack disappears.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Snopfg
   REAL, INTENT(IN) :: Covind
   INTEGER, INTENT(OUT) :: Hr6fg
   REAL, INTENT(OUT) :: Packf
   REAL, INTENT(OUT) :: Packi
   REAL, INTENT(OUT) :: Packw
   REAL, INTENT(OUT) :: Pack
   REAL, INTENT(OUT) :: Pdepth
   REAL, INTENT(OUT) :: Rdenpf
   REAL, INTENT(OUT) :: Covinx
   REAL, INTENT(OUT) :: Snocov
   REAL, INTENT(OUT) :: Dull
   REAL, INTENT(OUT) :: Albedo
   REAL, INTENT(OUT) :: Xlnmlt
   REAL, INTENT(OUT) :: Mneghs
   REAL, INTENT(OUT) :: Paktmp
   REAL, INTENT(OUT) :: Neghts
   REAL, INTENT(OUT) :: Packwc
   REAL, INTENT(OUT) :: Neght
   REAL, INTENT(OUT) :: Gmeltr
   REAL, INTENT(OUT) :: Compct
   REAL, INTENT(OUT) :: Snowep
   REAL, INTENT(OUT) :: Mostht
   REAL, INTENT(OUT) :: Vap

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SNOPFG - flag indicating whether to use energy balance (0) or
   !              degree-days (1)
   !     COVIND - ???
   !     HR6FG  - ???
   !     PACKF  - content of snowpack
   !     PACKW  - ???
   !     PACKI  - ???
   !     PACK   - ???
   !     PDEPTH - ???
   !     RDENPF - ???
   !     COVINX - ???
   !     SNOCOV - ???
   !     DULL   - ???
   !     ALBEDO - ???
   !     XLNMLT - ???
   !     MNEGHS - ???
   !     PAKTMP - ???
   !     NEGHTS - ???
   !     PACKWC - ???
   !     NEGHT  - ???
   !     GMELTR - ???
   !     COMPCT - ???
   !     SNOWEP - ???
   !     MOSTHT - ???
   !     VAP    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Hr6fg = 1
   Packf = 0.0
   Packi = 0.0
   Packw = 0.0
   Pack = 0.0
   Pdepth = 0.0
   Rdenpf = -1.0E30
   Covinx = 0.1 * Covind
   Snocov = 0.0
   Xlnmlt = 0.0
   Mneghs = -1.0E30
   Paktmp = 32.0
   Neghts = 0.0
   Packwc = -1.0E30
   Neght = -1.0E30
   Gmeltr = -1.0E30
   Compct = -1.0E30
   Mostht = -1.0E30

   IF (Snopfg == 0) THEN
      !       reset energy balance variables
      Dull = -1.0E30
      Albedo = -1.0E30
      Snowep = -1.0E30
      Vap = -1.0E30
   END IF

END SUBROUTINE nopack


SUBROUTINE snoacc(Frmrow, Torow)
   USE hspf_scratch_cplsn, ONLY: &
         sncf1, &
         sncf2, &
         snif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section SNOW.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SNOW2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i2, i5

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i5 = 5
   SNif(Torow) = SNif(Torow) + SNif(Frmrow)

   CALL accvec(i5, SNcf1(1, Frmrow), SNcf1(1, Torow))

   CALL accvec(i2, SNcf2(1, Frmrow), SNcf2(1, Torow))

END SUBROUTINE snoacc


SUBROUTINE snowev(Iregfg, Svp, Dewtmp, Airtmp, Snocov, Snoevp, Winmov, Lsno, Messu, Msgfl, Datim, &
      & Snowep, Packf, Pdepth, Packi, Ecnt1, Snowe, Vap)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate vapor pressures and rate of evaporation from snow.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Iregfg
   REAL, INTENT(IN), DIMENSION(40) :: Svp
   REAL, INTENT(IN) :: Dewtmp
   REAL, INTENT(IN) :: Airtmp
   REAL, INTENT(IN) :: Snocov
   REAL, INTENT(IN) :: Snoevp
   REAL, INTENT(IN) :: Winmov
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(INOUT) :: Snowep
   REAL, INTENT(INOUT) :: Packf
   REAL, INTENT(INOUT) :: Pdepth
   REAL, INTENT(INOUT) :: Packi
   INTEGER, INTENT(INOUT) :: Ecnt1
   REAL, INTENT(OUT) :: Snowe
   REAL, INTENT(INOUT) :: Vap

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IREGFG - irreqular calc needed flag
   !     SVP    - ???
   !     DEWTMP - ???
   !     AIRTMP - ???
   !     SNOCOV - ???
   !     SNOEVP - ???
   !     WINMOV - ???
   !     LSNO   - line number in the opn sequence block of uci
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file
   !     SNOWEP - ???
   !     PACKF  - content of snowpack
   !     PDEPTH - ???
   !     PACKI  - ???
   !     ECNT1  - ???
   !     SNOWE  - ???
   !     VAP    - ???
   !     DATIM  - date and time of day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: errors_before
   REAL :: dummy, satvap

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL vapor

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Iregfg == 1) THEN
      !       it is time to estimate - vapor press is in millibars
      errors_before = Ecnt1
      CALL vapor(Svp, Dewtmp, Lsno, Messu, Msgfl, Datim, Ecnt1, Vap)
      IF (Ecnt1 > errors_before) THEN
         Snowep = 0.0
         Snowe = 0.0
         RETURN
      END IF

      errors_before = Ecnt1
      CALL vapor(Svp, Airtmp, Lsno, Messu, Msgfl, Datim, Ecnt1, satvap)
      IF (Ecnt1 > errors_before) THEN
         Snowep = 0.0
         Snowe = 0.0
         RETURN
      END IF

      !       estimate rate of evap from pack - inches water equiv/ivl
      IF (Vap >= 6.108) THEN
         !         snow will not evaporate
         !         snowep is the potential rate of evap
         Snowep = 0.0
      ELSE
         !         evaportion is possible so calculate potential rate
         dummy = (satvap - Vap) * Snocov
         Snowep = Snoevp * 0.0002 * Winmov * dummy
      END IF

   END IF

   !     subtract snow evap from the pack
   IF (Snowep >= Packf) THEN
      !       the pack is gone - all liquid water will be released in
      !       module liquid, but may be refrozen by module icing
      Snowe = Packf
      Pdepth = 0.0
      Packi = 0.0
      Packf = 0.0
   ELSE
      !       subtract evaporation from the pack and continue calculations
      Pdepth = Pdepth * (1.0 - Snowep / Packf)
      Packf = Packf - Snowep
      Snowe = Snowep
      IF (Packi > Packf) Packi = Packf
   END IF

END SUBROUTINE snowev


SUBROUTINE vapor(Svp, Tmp, Lsno, Messu, Msgfl, Datim, Ecnt1, Vap)
   USE, INTRINSIC :: ieee_arithmetic, ONLY: &
         ieee_is_finite
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate the saturation vapor pressure (millibars)
   !     for the given temperature (deg F).

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN), DIMENSION(40) :: Svp
   REAL, INTENT(IN) :: Tmp
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(INOUT) :: Ecnt1
   REAL, INTENT(OUT) :: Vap

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SVP    - ???
   !     TMP    - ???
   !     LSNO   - line number in the opn sequence block of uci
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     ECNT1  - ???
   !     VAP    - ???
   !     DATIM  - date and time of day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: index, remain
   INTEGER :: lower, sclu, sgrp, upper
   LOGICAL :: valid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstd, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 302
   !     find the elements of SVP(*) which bracket this temperature
   Vap = 0.0
   valid = .FALSE.
   IF (ieee_is_finite(Tmp)) THEN
      index = (Tmp + 100.0) * 0.2
      valid = index >= 1.0 .AND. index < 40.0
   ELSE
      index = Tmp
   END IF

   IF (.NOT.valid) THEN
      !       saturation vapor pressure array is out of bounds
      CALL omstd(Datim)
      CALL omsti(Lsno)
      CALL omstr(index)
      CALL omstr(Tmp)
      sgrp = 2
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecnt1)
      RETURN
   END IF

   lower = int(index)
   upper = lower + 1
   remain = index - real(lower)

   !     do linear interpolation
   Vap = Svp(lower) + remain * (Svp(upper) - Svp(lower))

END SUBROUTINE vapor


SUBROUTINE warmup(Prain, Sumht, Neghts, Pdepth, Packf, Rnfrz)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Warm the pack to as much as 32 deg F, if possible
   !     neghts is the negative heat storage in the pack.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Prain
   REAL, INTENT(INOUT) :: Sumht
   REAL, INTENT(INOUT) :: Neghts
   REAL, INTENT(INOUT) :: Pdepth
   REAL, INTENT(INOUT) :: Packf
   REAL, INTENT(INOUT) :: Rnfrz

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PRAIN  - ???
   !     SUMHT  - ???
   !     NEGHTS - ???
   !     PDEPTH - ???
   !     PACKF  - content of snowpack
   !     RNFRZ  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Sumht > 0.0) THEN
      !       there is heat available to warm the pack
      IF (Sumht > Neghts) THEN
         !         there is more than enough heat to get to 32 deg f
         Sumht = Sumht - Neghts
         Neghts = 0.0
      ELSE
         !         there is not enough
         Neghts = Neghts - Sumht
         Sumht = 0.0
      END IF
   END IF

   !     use up some or all of the latent heat of rain.
   !     since negative heat is considered in inches of water to melt the
   !     frozen contents of the snowpack, the heat energy released
   !     in freezing (the latent heat of fusion) is subtractable
   !     without any conversion.
   IF (Prain > 0.0) THEN
      !       there is rain entering the pack
      IF (Prain > Neghts) THEN
         !         there is more than enough heat to get to 32 deg f
         !         rnfrz is the amount of rain which freezes
         Rnfrz = Neghts
         Packf = Packf + Rnfrz
         Neghts = 0.0
      ELSE
         !         there is not enough latent heat to get to 32 deg f
         !         all rain entering pack will freeze
         Rnfrz = Prain
         Neghts = Neghts - Prain
         Packf = Packf + Prain
      END IF

      !       assume freezing rain does not increase depth
      !       of pack, unless relative density is >= 1.0
      IF (Packf > Pdepth) Pdepth = Packf
   ELSE
      !       no addition of rain to the pack means no freezing of rain
      Rnfrz = 0.0
   END IF

END SUBROUTINE warmup


SUBROUTINE snoprt(Unitfg, Lev, Printu, Operfg, Binu)
   USE hspf_scratch_cplsn, ONLY: &
         bflag, &
         datim, &
         lsno, &
         messu, &
         msgfl, &
         pflag, &
         sncf1, &
         sncf2, &
         snif, &
         snopfg, &
         snst1, &
         snst2, &
         snst3, &
         snst4, &
         snwcnt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, calculate
   !     water balance and print out results.  NOTE: Local arrays have
   !     identical sizes and structures to the corresponding arrays in
   !     the OSV, apart from dropping the dimension LEV, for fluxes

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(IN) :: Operfg
   INTEGER, INTENT(INOUT) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UNITFG - output units   1-english, 2-metric
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     OPERFG - operation flag   1-perlnd, 2-implnd
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS-SCRTCH, VERSION SNOW2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i2, i3, i5, i7
   REAL, DIMENSION(22) :: aprint
   CHARACTER(8), DIMENSION(5) :: ccflx1, csnst2
   CHARACTER(256), DIMENSION(22) :: chead
   INTEGER, DIMENSION(22) :: clen
   CHARACTER(8), DIMENSION(7) :: cstat1
   CHARACTER(8), DIMENSION(3) :: cstat3
   REAL :: dfacta, dfactb, piflx, ppack, ppacks, tfacta, tfactb
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(5) :: pcflx1
   REAL, DIMENSION(2) :: pcflx2
   REAL, DIMENSION(7) :: pstat1
   REAL, DIMENSION(3) :: pstat3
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
   i7 = 7

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat1(1) = "PACKF"
   cstat1(2) = "PACKW"
   cstat1(3) = "PACKI"
   cstat1(4) = "PDEPTH"
   cstat1(5) = "COVINX"
   cstat1(6) = "NEGHTS"
   cstat1(7) = "XLNMLT"
   csnst2(1) = "RDENPF"
   csnst2(2) = "SKYCLR"
   csnst2(3) = "SNOCOV"
   csnst2(4) = "DULL"
   csnst2(5) = "ALBEDO"
   cstat3(1) = "PAKTMP"
   cstat3(2) = "DEWTMP"
   cstat3(3) = "SNOTMP"
   ccflx1(1) = "SNOWF"
   ccflx1(2) = "PRAIN"
   ccflx1(3) = "SNOWE"
   ccflx1(4) = "WYIELD"
   ccflx1(5) = "MELT"

   !     assign values to parameters used for conversion from internal
   !     to external units

   IF (Unitfg == 1) THEN
      !       english system, parameters for variables with depth units
      dfacta = 1.0
      dfactb = 0.0
      !       parameters for variables with temperature units
      tfacta = 1.0
      tfactb = 0.0
   ELSE
      !       metric system, parameters for variables with depth units
      dfacta = 25.4
      dfactb = 0.0
      !       parameters for variables with temperature units
      tfacta = 0.555
      tfactb = -17.777
   END IF

   !     dimensionless state variables do not have to be converted

   !     convert to external units

   !     state variables with depth units
   CALL trnvec(i7, SNst1, dfacta, dfactb, pstat1)

   !     initial and final pack storages
   ppacks = SNst4(Lev) * dfacta
   ppack = SNst4(1) * dfacta

   !     state variables with temperature units
   CALL trnvec(i3, SNst3, tfacta, tfactb, pstat3)
   !     fluxes - depth units

   !     input flux
   piflx = SNif(Lev) * dfacta

   !     computed fluxes
   CALL trnvec(i5, SNcf1(1, Lev), dfacta, dfactb, pcflx1)

   CALL trnvec(i2, SNcf2(1, Lev), dfacta, dfactb, pcflx2)

   IF (Printu > 0 .AND. PFlag(2) <= Lev) THEN
      !       do printout, on unit PRINTU
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** SNOW ***")
   END IF

   IF (ppack > 0.0) THEN
      IF (Printu > 0 .AND. PFlag(2) <= Lev) THEN
         !         write out state variables
         WRITE(Printu, 99002)
         99002 FORMAT(/, "   STATE VARIABLES                   PACK     PACKF", &
               &"     PACKW     PACKI    PDEPTH    COVINX    NEGHTS    XLNMLT")

         IF (Unitfg == 1) THEN
            WRITE(Printu, 99003)
            99003 FORMAT(" ", 30X, 8(8X, "IN"))
         ELSE
            WRITE(Printu, 99004)
            99004 FORMAT(" ", 30X, 8(8X, "MM"))
         END IF

         WRITE(Printu, 99005) ppack, pstat1
         99005 FORMAT(" ", 30X, 8F10.2)
      END IF
      !       no pack
   ELSE IF (Printu > 0 .AND. PFlag(2) <= Lev) THEN
      WRITE(Printu, 99013)
      99013 FORMAT(/, "   NO PACK")

   END IF

   IF (Binu > 0 .AND. abs(BFlag(2)) <= Lev) THEN
      !       compile values for binary printout
      acnt = acnt + 1
      aprint(acnt) = ppack
      chead(acnt) = "PACK"
      clen(acnt) = 4
      DO i = 1, 7
         acnt = acnt + 1
         aprint(acnt) = pstat1(i)
         chead(acnt) = cstat1(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (SNopfg == 0) THEN
      IF (ppack > 0.0) THEN
         !         energy balance method
         IF (Printu > 0 .AND. PFlag(2) <= Lev) THEN
            WRITE(Printu, 99006)
            99006 FORMAT(/, " ", 30X, "    RDENPF    SKYCLR    SNOCOV      DULL", &
                  &"    ALBEDO    PAKTMP    DEWTMP   SNOWTMP")

            IF (Unitfg == 1) THEN
               WRITE(Printu, 99007)
               99007 FORMAT(" ", 80X, 3(5X, "DEG F"))
            ELSE
               WRITE(Printu, 99008)
               99008 FORMAT(" ", 80X, 3(5X, "DEG C"))
            END IF

            WRITE(Printu, 99009) SNst2, pstat3
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(2)) <= Lev) THEN
         !         compile values for binary printout
         DO i = 1, 5
            acnt = acnt + 1
            aprint(acnt) = SNst2(i)
            chead(acnt) = csnst2(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pstat3(i)
            chead(acnt) = cstat3(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   ELSE
      IF (ppack > 0.0) THEN
         !         degree-day method
         IF (Printu > 0 .AND. PFlag(2) <= Lev) THEN
            WRITE(Printu, 99010)
            99010 FORMAT(/, " ", 30X, "    RDENPF    SNOCOV    PAKTMP    DEWTMP", "   SNOWTMP")

            IF (Unitfg == 1) THEN
               WRITE(Printu, 99011)
               99011 FORMAT(" ", 50X, 3(5X, "DEG F"))
            ELSE
               WRITE(Printu, 99012)
               99012 FORMAT(" ", 50X, 3(5X, "DEG C"))
            END IF

            WRITE(Printu, 99009) SNst2(1), SNst2(3), pstat3
         END IF
      END IF
      IF (Binu > 0 .AND. abs(BFlag(2)) <= Lev) THEN
         !         compile values for binary printout
         acnt = acnt + 1
         aprint(acnt) = SNst2(1)
         chead(acnt) = csnst2(1)
         clen(acnt) = len_trim(chead(acnt))
         acnt = acnt + 1
         aprint(acnt) = SNst2(3)
         chead(acnt) = csnst2(3)
         clen(acnt) = len_trim(chead(acnt))
         DO i = 1, 3
            acnt = acnt + 1
            aprint(acnt) = pstat3(i)
            chead(acnt) = cstat3(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     see whether there are any fluxes to write out
   IF (pcflx2(1) > 0.0 .OR. abs(pcflx2(2)) > 0.005) THEN
      !       there was some change in the contents of the pack so we
      !       have printout
      IF (Printu > 0 .AND. PFlag(2) <= Lev) THEN
         WRITE(Printu, 99014)
         99014 FORMAT(/, "   FLUXES", 22X, &
               &"    PRECIP     SNOWF     PRAIN     SNOWE    WYIELD      MELT")

         IF (Unitfg == 1) THEN
            WRITE(Printu, 99015)
            99015 FORMAT(" ", 30X, 6(8X, "IN"))
         ELSE
            WRITE(Printu, 99016)
            99016 FORMAT(" ", 30X, 6(8X, "MM"))
         END IF

         WRITE(Printu, 99017) piflx, pcflx1
         99017 FORMAT(" ", 30X, 6F10.2)
      END IF
   END IF
   IF (Binu > 0 .AND. abs(BFlag(2)) <= Lev) THEN
      !       compile values for binary printout
      acnt = acnt + 1
      aprint(acnt) = piflx
      chead(acnt) = "PRECIP"
      clen(acnt) = 6
      DO i = 1, 5
         acnt = acnt + 1
         aprint(acnt) = pcflx1(i)
         chead(acnt) = ccflx1(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (pcflx2(1) > 0.0 .OR. abs(pcflx2(2)) > 0.005) THEN
      !       material balance check and report
      IF (Unitfg == 1) THEN
         !         english
         unitid = "  INCHES"
      ELSE
         !         metric
         unitid = "      MM"
      END IF

      CALL balchk(i1, LSno, DAtim, MEssu, Printu, MSgfl, ppacks, ppack, pcflx2(1), pcflx2(2), &
            & unitid, i1, SNwcnt(1))

   ELSE
      !       no fluxes to report
      IF (Printu > 0 .AND. PFlag(2) <= Lev) WRITE(Printu, 99018)
      99018 FORMAT(/, "   FLUXES ALL ZERO")
   END IF

   IF (Binu > 0 .AND. abs(BFlag(2)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(2) > 0) THEN
         !         at start of run, write the header
         IF (Operfg == 1) THEN
            !           WRITE (BINU) I0,'PERLND  ',LSNO,'SNOW    ',
            !    1            (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
            CALL binhed(Binu, "PERLND  ", LSno, "SNOW    ", acnt, clen, chead)
         ELSE IF (Operfg == 2) THEN
            !           WRITE (BINU) I0,'IMPLND  ',LSNO,'SNOW    ',
            !    1            (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
            CALL binhed(Binu, "IMPLND  ", LSno, "SNOW    ", acnt, clen, chead)
         END IF
         !         set bflag to negative to not write headers anymore
         BFlag(2) = -BFlag(2)
      END IF
      IF (Operfg == 1) THEN
         !         WRITE (BINU) I1,'PERLND  ', LSNO,'SNOW    ',UNITFG,
         !    1                 LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
         CALL binrec(Binu, "PERLND  ", LSno, "SNOW    ", Unitfg, Lev, exdat, acnt, aprint)
      ELSE IF (Operfg == 2) THEN
         !         WRITE (BINU) I1,'IMPLND  ', LSNO,'SNOW    ',UNITFG,
         !    1                 LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
         CALL binrec(Binu, "IMPLND  ", LSno, "SNOW    ", Unitfg, Lev, exdat, acnt, aprint)
      END IF
   END IF
   99009 FORMAT(" ", 30X, 3F10.2, f10.1, f10.2, 3F10.1)

END SUBROUTINE snoprt


SUBROUTINE snorst(Lev)
   USE hspf_scratch_cplsn, ONLY: &
         sncf1, &
         sncf2, &
         snif, &
         snst4
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables
   !     used in material balance check for section SNOW.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SNOW2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i2, i5

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i5 = 5

   !     set flux accumulators to zero
   SNif(Lev) = 0.0

   CALL setvec(i5, 0.0, SNcf1(1, Lev))

   CALL setvec(i2, 0.0, SNcf2(1, Lev))

   !     keep present pack storage in state variable used for
   !     material balance check

   SNst4(Lev) = SNst4(1)

END SUBROUTINE snorst


SUBROUTINE snowpb
   USE hspf_scratch_cplsn, ONLY: &
         ivl1, &
         melt, &
         meltfp, &
         prain, &
         prnfp, &
         rainf, &
         rnffp, &
         snefp, &
         snffp, &
         snowe, &
         snowf, &
         wyfp, &
         wyield
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section SNOW.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION SNOW2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (SNffp >= 1) PAd(SNffp + IVl1) = SNowf

   IF (PRnfp >= 1) PAd(PRnfp + IVl1) = PRain

   IF (RNffp >= 1) PAd(RNffp + IVl1) = RAinf

   IF (SNefp >= 1) PAd(SNefp + IVl1) = SNowe

   IF (WYfp >= 1) PAd(WYfp + IVl1) = WYield

   IF (MEltfp >= 1) PAd(MEltfp + IVl1) = MElt

END SUBROUTINE snowpb


SUBROUTINE snowpt
   USE hspf_scratch_cplsn, ONLY: &
         albedo, &
         albfp, &
         covinx, &
         covxfp, &
         dewtfp, &
         dewtmp, &
         dull, &
         dullfp, &
         ivl1, &
         neghts, &
         nhtsfp, &
         pack, &
         packf, &
         packfp, &
         packi, &
         packw, &
         paktfp, &
         paktmp, &
         pdepfp, &
         pdepth, &
         pffp, &
         pifp, &
         pwfp, &
         rdenpf, &
         rdpffp, &
         skycfp, &
         skyclr, &
         snocfp, &
         snocov, &
         snotfp, &
         snotmp, &
         xlnmfp, &
         xlnmlt
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section SNOW.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH VERSION SNOW2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (PFfp >= 1) PAd(PFfp + IVl1) = PAckf

   IF (PDepfp >= 1) PAd(PDepfp + IVl1) = PDepth

   IF (RDpffp >= 1) PAd(RDpffp + IVl1) = RDenpf

   IF (SNocfp >= 1) PAd(SNocfp + IVl1) = SNocov

   IF (PWfp >= 1) PAd(PWfp + IVl1) = PAckw

   IF (PIfp >= 1) PAd(PIfp + IVl1) = PAcki

   IF (PAktfp >= 1) PAd(PAktfp + IVl1) = PAktmp

   IF (ALbfp >= 1) PAd(ALbfp + IVl1) = ALbedo

   IF (PAckfp >= 1) PAd(PAckfp + IVl1) = PAck

   IF (COvxfp >= 1) PAd(COvxfp + IVl1) = COvinx

   IF (NHtsfp >= 1) PAd(NHtsfp + IVl1) = NEghts

   IF (XLnmfp >= 1) PAd(XLnmfp + IVl1) = XLnmlt

   IF (SKycfp >= 1) PAd(SKycfp + IVl1) = SKyclr

   IF (DUllfp >= 1) PAd(DUllfp + IVl1) = DUll

   IF (DEwtfp >= 1) PAd(DEwtfp + IVl1) = DEwtmp

   IF (SNotfp >= 1) PAd(SNotfp + IVl1) = SNotmp

END SUBROUTINE snowpt


SUBROUTINE albed(Mon, Lat, Dull, Albedo)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate albedo from dullness index.  The equation used depends
   !     on the season, which is a function of time of year and hemisphere
   !     - positive latitude is n hemisphere.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mon
   REAL, INTENT(IN) :: Lat
   REAL, INTENT(IN) :: Dull
   REAL, INTENT(INOUT) :: Albedo

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MON    - month of year
   !     LAT    - latitude
   !     DULL   - dullness index of snow pack
   !     ALBEDO - albedo of snow pack

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: eqn

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Mon <= 3 .OR. Mon >= 10) THEN
      !       winter time
      IF (Lat >= 0.0) THEN
         eqn = 1
      ELSE
         eqn = 2
      END IF
      !       summer time
   ELSE IF (Lat >= 0.0) THEN
      eqn = 2
   ELSE
      eqn = 1
   END IF

   !     estimate albedo of snow pack from dullness index
   IF (eqn == 1) THEN
      Albedo = 0.85 - 0.07 * sqrt(Dull / 24.0)
      IF (Albedo < 0.6) Albedo = 0.6
   ELSE
      Albedo = 0.80 - 0.10 * sqrt(Dull / 24.0)
      IF (Albedo < 0.45) Albedo = 0.45
   END IF

END SUBROUTINE albed


SUBROUTINE degday(Airtmp, Tbase, Dayfg, Vkmfg, Kmeltm, Mon, Day, Nxtmon, Ndays, Kmelt, Mostht)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Approximate rate of heat exchange (except components supplied
   !     by ground melt and rain heat) using degree-day parameter.  Units
   !     are inches of water with equivalent latent heat/ivl.
   !     These calculations are done intermittently.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Airtmp
   REAL, INTENT(IN) :: Tbase
   INTEGER, INTENT(IN) :: Dayfg
   INTEGER, INTENT(IN) :: Vkmfg
   REAL, INTENT(IN), DIMENSION(12) :: Kmeltm
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(INOUT) :: Kmelt
   REAL, INTENT(OUT) :: Mostht

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MON    - calendar month
   !     MOSTHT - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !       kmelt is allowed to vary throughout the year
   !       interpolate for the daily value
   !       linearly interpolate kmelt between two values from the
   !       monthly array kmeltm(12)

   !         kmelt does not vary throughout the year and
   !         has been supplied by the run interpreter
   IF (Vkmfg == 1) Kmelt = dayval(Kmeltm(Mon), Kmeltm(Nxtmon), Day, Ndays)

   Mostht = Kmelt * (Airtmp - Tbase)

END SUBROUTINE degday
