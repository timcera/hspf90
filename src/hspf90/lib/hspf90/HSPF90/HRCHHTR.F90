SUBROUTINE phtrch(Osvrec)
   USE hspf_crintp_storage, ONLY: &
         outlev => crinv2_outlev
   USE hspf_scratch_crhht, ONLY: &
         bedflg, &
         cfpres, &
         delh, &
         delt60, &
         deltt, &
         elev, &
         htpm, &
         htst2, &
         htwcnt, &
         kgrnd, &
         kmud, &
         lapse, &
         messu, &
         msgfl, &
         muddep, &
         rheat, &
         shadfg, &
         tgflg, &
         tgrnd, &
         tgrndm, &
         tmud, &
         tmuddt, &
         tstop, &
         tw, &
         uunits, &
         vol
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section htrch of the rchres application
   !     module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Osvrec

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OSVREC - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HTRCH1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER :: clen, cont, i1, initfg, ix, iy, j, sclu, sgrp
   INTEGER, DIMENSION(3) :: ival
   REAL, DIMENSION(7) :: rval

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, pshade, rtable, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(/, " PROCESSING INPUT FOR SECTION HTRCH")
   END IF

   i1 = 1

   HTwcnt = 0

   !     read in dry air lapse rate - deg c/ft
   sclu = 344
   sgrp = 1
   initfg = 1
   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99001)(LApse(j), j = 1, 8)

   initfg = 0
   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99001)(LApse(j), j = 9, 16)

   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99001)(LApse(j), j = 17, 24)

   !     bed conduction flags - table-type heat-bed-flags
   ix = 21
   iy = 3
   CALL itable(ix, i1, iy, UUnits, ival)
   BEdflg = ival(1)
   TGflg = ival(2)
   TStop = ival(3)

   !     other heat parameters - table-type heat-parm
   ix = 22
   iy = 6
   CALL rtable(ix, i1, iy, UUnits, HTpm)

   !     bed heat conduction tables
   IF (BEdflg > 0) THEN
      IF (BEdflg/=3) THEN
         !         heat bed conduction parameters - table-type heat-bed-parm
         ix = 23
         iy = 4
         CALL rtable(ix, i1, iy, UUnits, rval)
         MUddep = rval(1)
         TGrnd = rval(2)
         KMud = rval(3)
         KGrnd = rval(4)

         !         convert rate coefficients from kcal/m2/C/hr to kcal/m2/C/ivl
         KMud = KMud * DElt60
         KGrnd = KGrnd * DElt60
      END IF

      IF ((BEdflg/=3) .AND. (TGflg == 3)) THEN
         !         monthly values of ground temp - table-type mon-heat-tgrnd
         ix = 24
         iy = 12
         CALL rtable(ix, i1, iy, UUnits, TGrndm)
      END IF

      IF (BEdflg == 3) THEN
         !         sediment-water heat fluxes - table-type heat-bed-delh
         ix = 25
         iy = TStop
         CALL rtable(ix, i1, iy, UUnits, DElh)

         !         temp changes in last tstop ivls - table-type heat-bed-deltt
         ix = 26
         iy = TStop
         CALL rtable(ix, i1, iy, UUnits, DEltt)
      END IF
   END IF

   !     shade parameters - table-type shade-parm
   ix = 35
   iy = 7
   CALL rtable(ix, i1, iy, UUnits, rval)

   SHadfg = INT(rval(1), KIND=KIND(SHadfg))
   !       process rest of shade inputs
   IF (SHadfg == 1) CALL pshade(rval)

   !     calculate the pressure correction factor for conductive-
   !     convective heat transport
   CFpres = ((288.0 - 0.001981 * ELev) / 288.0)**5.256

   !     initial temperatures - table-type heat-init
   ix = 27
   iy = 2
   CALL rtable(ix, i1, iy, UUnits, HTst2)

   !     compute initial value of heat storage
   RHeat = TW * VOl

   !     compute initial tmud and tmuddt for brock/caupp model
   !     assume tmud= tw and tmuddt is small + negative (at midnight)
   IF (BEdflg == 2) THEN
      TMud = TW
      TMuddt = -0.1
   END IF

   IF (SHadfg == 1) THEN
      !       need SHADE module OSV
      Osvrec = max(Osvrec, 106)
   ELSE
      !       only need HTRCH OSV
      Osvrec = max(Osvrec, 30)
   END IF

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99003)
      99003 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION HTRCH")
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(8F10.0)

END SUBROUTINE phtrch


FUNCTION lvapor(tmp)
   REAL, INTENT(IN) :: tmp
   REAL :: lvapor
   !     define vapor function based on temperature (deg c); vapor
   !     pressure is expressed in millibars
   lvapor = 33.8639 * ( &
         (0.00738 * tmp + 0.8072)**8 - 0.000019 * abs(1.8 * tmp + 48.0) + 0.001316)
END FUNCTION lvapor


SUBROUTINE htrch
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_scratch_crhht, ONLY: &
         adfg, &
         airtmp, &
         avdep, &
         avdfp, &
         bedflg, &
         ccfp, &
         cfpres, &
         cfsaex, &
         cloud, &
         datim, &
         day, &
         dayfg, &
         delh, &
         delt, &
         delt60, &
         deltt, &
         dewfp, &
         dewtmp, &
         dsolar, &
         dsolfp, &
         eldat, &
         eovol, &
         erovol, &
         gatfp, &
         gatmp, &
         hr, &
         htcf4, &
         htexch, &
         htwcnt, &
         hydrfg, &
         iheat, &
         ihtfp, &
         iunits, &
         ivl1, &
         katrad, &
         kcond, &
         kevap, &
         kgrnd, &
         kmud, &
         lapse, &
         messu, &
         mon, &
         msgfl, &
         muddep, &
         ndays, &
         nexits, &
         nxtmon, &
         oheat, &
         prec, &
         precfp, &
         qbed, &
         qcon, &
         qevap, &
         qlongw, &
         qprec, &
         qsolar, &
         qtotal, &
         rchno, &
         rheat, &
         roheat, &
         shadfg, &
         solfp, &
         solrad, &
         sovol, &
         srovol, &
         tgflg, &
         tgrnd, &
         tgrndm, &
         tgrndx, &
         tmud, &
         tmuddt, &
         tstop, &
         tw, &
         uunits, &
         vol, &
         vols, &
         wdfp, &
         wind
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate heat exchange and water temperature

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HTRCH2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: msecnm, optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: avdepe, cldfac, cvqt, delttw, evap, mprec, otw, rtw, spd, srad, takelv, tmp, twkelv, &
         & tws, vpresa, vpresw
   REAL(KIND=REAL64) :: dtw
   INTEGER :: flgval, i, reqfg, sclu, sgrp
   CHARACTER(6) :: opfgnm, tsnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval
   REAL, EXTERNAL :: lvapor

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam, msecnm/"RCHRES", "HTRCH ", "HYDR  "/

   !  + + + EXTERNALS + + +
   EXTERNAL advect, bedht2, hreqts, omsg, omstd, omsti, omstr, ratemp, shadeh

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get input time series; inflow of heat to rch/res is
   !     expressed in kcal.vol/l.ivl; heat is relative to 0 degreees c
   IF (IHtfp > 0) THEN
      IHeat = PAd(IHtfp + IVl1)
   ELSE
      IHeat = 0.0
   END IF

   !     volume of water in rch/res is obtained from inpad if module
   !     section hydr is inactive for this operation; avdepe is the
   !     average depth in english units
   IF (HYdrfg == 0) THEN
      !THJ        AVDEP= PAD(AVDFP + IVL1)
      reqfg = 3
      msecnm = "HYDR  "
      tsnam = "AVDEP "
      CALL hreqts(AVdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AVdep)
   END IF

   !     convert average depth to english units and surface area to
   !     metric units, if necesary, for htrch calculations
   IF (UUnits == 2) THEN
      avdepe = AVdep * 3.28
   ELSE
      avdepe = AVdep
   END IF

   !     adcalc is always active if constituents are being simulated,
   !     so time series obtained from it do not have to be read from
   !     inpad

   !     perform advection; watertemp tw is treated as a concentration
   !     also save TW (TWS) for later use in the bed conduction models
   dtw = TW
   tws = TW
   CALL advect(IHeat, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, dtw, ROheat, OHeat)
   IF (dtw > 66.0) THEN
      IF (ADfg < 2) THEN
         !         warning - water temperature is too high,
         !         may result in instability in OXREA
         CALL omstd(DAtim)
         CALL omsti(RChno)
         rtw = REAL(dtw, KIND=KIND(rtw))
         CALL omstr(rtw)
         sclu = 344
         sgrp = 21
         CALL omsg(MEssu, MSgfl, sclu, sgrp, HTwcnt)
      ELSE
         !         reset water temp to value prior to advection
         dtw = tws
      END IF
   END IF
   TW = REAL(dtw, KIND=KIND(TW))

   !     simulate heat exchange with the atmosphere

   !     calculate solar radiation absorbed(qsolar); solrad,
   !     which is expressed in langleys/ivl, is the solar
   !     radiation at gage corrected for location of reach;

   !THJ      SOLRAD= PAD(SOLFP + IVL1)
   reqfg = 2
   tsnam = "SOLRAD"
   CALL hreqts(SOlfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, SOlrad)

   IF (SHadfg == 1) THEN
      !       perform shading calculations

      IF (DAyfg == 1) THEN
         !         get total daily input radiation
         !THJ          DSOL= PAD(DSOLFP+ IVL1)
         reqfg = 4
         tsnam = "DSOLAR"
         opfgnm = "SHADFG"
         flgval = 1
         CALL hreqts(DSolfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, flgval, DSolar)
      END IF

      !       use shade module to compute solar radiation absorbed by stream
      CALL shadeh(srad)
      !       10.0 is the conversion from ly/ivl to kcal/m2.ivl.
      QSolar = srad * 10.0
   ELSE
      !       use constant shading factor
      !       0.97 accounts for surface reflection (assumed 3 percent);
      !       cfsaex is the ratio of radiation incident to water surface
      !       to gage radiation values (accounts for regional
      !       differences, shading of water surface,etc);
      !       10.0 is the conversion from ly/ivl to kcal/m2.ivl.
      QSolar = 0.97 * CFsaex * SOlrad * 10.0
   END IF

   !     calculate heat transfer rates for water surface; units are
   !     kcal/m2.ivl

   !     get quantity of precipitation and convert ft/ivl to m/ivl,
   !     if necessary
   IF (PRecfp > 0) THEN
      PRec = PAd(PRecfp + IVl1)
      IF (PRec > 0.0) THEN
         IF (IUnits == 2) THEN
            mprec = PRec
         ELSE
            mprec = PRec / 3.2808
         END IF

         !         calculate heat added by precip, assuming temperature is
         !         equal to reach/res water temperature
         QPrec = mprec * TW * 1000.0
      ELSE
         QPrec = 0.0
         mprec = 0.0
      END IF

   ELSE
      !       precipitation not considered
      QPrec = 0.0
      mprec = 0.0
   END IF

   !     calculate cloud cover factor for determination of
   !     atmospheric longwave radiation
   !THJ      CLOUD = PAD(CCFP+IVL1)
   reqfg = 2
   tsnam = "CLOUD "
   CALL hreqts(CCfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, msecnm, &
         & opfgnm, flgval, CLoud)
   cldfac = 1.0 + (0.0017 * (CLoud**2))

   !     get gage air temperature
   !THJ      GATMP = PAD(GATFP+IVL1)
   reqfg = 2
   tsnam = "GATMP "
   CALL hreqts(GAtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, GAtmp)

   !     get gage dewpoint temperature
   !THJ      DEWTMP= PAD(DEWFP+IVL1)
   reqfg = 2
   tsnam = "DEWTMP"
   CALL hreqts(DEwfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, DEwtmp)

   !     get wind movement expressed in m/ivl
   !BRB  WIND  = PAD(WDFP+IVL1)
   reqfg = 2
   tsnam = "WIND  "
   CALL hreqts(WDfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, msecnm, &
         & opfgnm, flgval, WInd)

   !     correct air temperature for elevation differences
   CALL ratemp(mprec, DElt, LApse, GAtmp, ELdat, HR, AIrtmp)

   IF (avdepe > 0.17) THEN

      !       convert water temperature and air temperature to degrees
      !       kelvin for determination of atmospheric longwave radiation
      twkelv = TW + 273.16
      takelv = AIrtmp + 273.16

      !       calculate net flux of longwave radiation; qlongw is expressed
      !       in kcal/m2.ivl; 4.73e-8 is the stephan-boltzmann constant
      !       multiplied by .97 to account for emissivity of water; katrad
      !       is the atmospheric longwave radiation coefficient
      !       (changed sign of qlongw to make it consistent with other
      !       fluxes; ie, positive = gain of heat by reach; brb 6/95)
      QLongw = 4.73E-8 * ((twkelv**4) - KAtrad * 1.0E-6 * cldfac * (takelv**6)) * DElt60 * (-1.0)

      !       calculate conductive-convective heat transport; qcon is
      !       expressed in kcal/m2.ivl; kcond is the heat transport
      !       coefficient for conduction-convection
      !       (changed sign of qcon to make it consistent with other
      !       fluxes; ie, positive = gain of heat by reach; brb 6/95)
      QCon = CFpres * KCond * (1.0E-4) * WInd * (AIrtmp - TW)

      !       determine vapor pressure of air above water surface; vpresa
      !       is expressed in millibars
      vpresa = lvapor(DEwtmp)

      !       determine saturation vapor pressure at the water surface;
      !       vpresw is expressed in millibars
      vpresw = lvapor(TW)

      !       calculate quantity of water evaporated during interval; evap
      !       is expressed in meters/ivl; kevap is the evaporation
      !       coefficient
      evap = KEvap * (1.0E-9) * WInd * (vpresw - vpresa)

      !       calculate heat loss due to evaporation; qevap is expressed in
      !       kcal/m2.ivl; (597300. - 570.*tw)= latent heat of vaporization
      !       (597.3 - .57*tw) multiplied by the density of water
      !       (1000 kg/m3)
      !       (changed sign of qevap to make it consistent with other
      !       fluxes; ie, positive = gain of heat by reach; brb 6/95)
      QEvap = (597300.0 - 570.0 * TW) * evap * (-1.0)

      !       bed conduction
      !       first get ground temperature if method 1 or 2
      IF (BEdflg == 1 .OR. BEdflg == 2) THEN
         IF (TGflg == 1) THEN
            !           user-defined timeseries of ground temperature
            !THJ            TGRND= PAD(TGRNDX + IVL1)
            reqfg = 4
            tsnam = "TGRND "
            opfgnm = "BEDFLG"
            CALL hreqts(TGrndx, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
                  & secnam, msecnm, opfgnm, BEdflg, TGrnd)
         ELSE IF (TGflg == 2) THEN
            !           single used-defined value
         ELSE IF (TGflg == 3) THEN
            !           monthly values supplied by user
            IF (DAyfg == 1) TGrnd = dayval(TGrndm(MOn), TGrndm(NXtmon), DAy, NDays)
         END IF
      END IF

      !       compute conduction heat flux
      IF (BEdflg == 1) THEN
         !         one-layer bed conduction model
         QBed = KMud * (TGrnd - TW)
      ELSE IF (BEdflg == 2) THEN
         !         two-layer bed conduction model - brock/caupp
         CALL bedht2(TW, KMud, KGrnd, MUddep, TGrnd, TMud, TMuddt, QBed)
      ELSE IF (BEdflg == 3) THEN
         !         Jobson's bed conduction model; set qbed to 0 initially
         !         in order to compute preliminary deltt which will be
         !         used later for computing qbed
         QBed = 0.0
      ELSE
         !         no bed conductance
         QBed = 0.0
      END IF

      !       calculate total heat exchange at water surface; qtotal is
      !       expressed in kcal/m2.ivl
      QTotal = QSolar + QLongw + QCon + QEvap + QPrec + QBed

      IF (abs(QTotal) > 1.0) THEN
         !         if net heat flux > 1 kcal/m2.ivl, calculate new water
         !         temperature

         !         solution technique requires sum of partial derivatives of
         !         qlongw, qcon, and qevap with respect to water temperature;
         !         this value, spd, is derived by a series of three sets
         !         of operations; the actual value of spd is not derived
         !         until the last operation

         spd = 18.92E-8 * (twkelv**3) * DElt60 + CFpres * KCond * 1.0E-4 * WInd
         spd = spd + KEvap * 1.0E-9 * WInd * 588750.0 * &
               & (0.4436 + TW * (28.63195E-3 + TW * (0.8E-3 + TW * (0.01124E-3 + TW * 0.00013E-3))))
         spd = 0.5 * spd

         !         calculate conversion factor to convert total heat exchange
         !         expressed in kcal/m2.ivl to degrees c/ivl for the volume
         !         of water in the reach;
         !         3.281e-3= (1000 cal/kcal)*(1 m3/10e6 cm3)*(3.281 ft/m)
         cvqt = (3.281E-3) / avdepe

         !         calculate change in water temperature
         !         (if Jobsons bed conduction method is being used,
         !         this is a preliminary calculation of TW and DELTTW)
         delttw = cvqt * QTotal / (1.0 + spd * cvqt)
         otw = TW
         TW = TW + delttw
         IF (TW < 0.04) THEN
            delttw = delttw + 0.04 - TW
            TW = 0.04
         END IF

         IF (BEdflg == 3) THEN
            !           Jobson's bed conductance model
            IF (tws < -1.0E10) THEN
               DEltt(1) = 0.0
            ELSE
               DEltt(1) = TW - tws
            END IF
            DO i = 1, TStop
               QBed = QBed + DElh(i) * DEltt(i)
            END DO
            QTotal = QTotal + QBed
            !           recalculate change in water temperature
            delttw = cvqt * QTotal / (1.0 + spd * cvqt)
            TW = otw + delttw
            IF (TW < 0.04) THEN
               delttw = delttw + 0.04 - TW
               TW = 0.04
            END IF
         END IF

         HTexch = REAL(delttw * VOl, KIND=KIND(HTexch))
      ELSE
         !         water temperature remains unchanged
         HTexch = 0.0
      END IF

   ELSE
      !       there is too little water in reach to simulate heat exchange
      !       with atmosphere; set water temp to air temp
      delttw = AIrtmp - TW
      TW = AIrtmp
      IF (TW < 0.04) THEN
         delttw = delttw + 0.04 - TW
         TW = 0.04
      END IF
      HTexch = REAL(delttw * VOl, KIND=KIND(HTexch))
      !       set all atmospheric/bed fluxes to 0
      DO i = 1, 7
         HTcf4(i, 1) = 0.0
      END DO

   END IF

   !     update deltt array for next time step of
   !     jobsons bed conductance model
   IF (BEdflg == 3) THEN
      IF (tws < -1.0E10 .OR. TW < -1.0E10) THEN
         DEltt(1) = 0.0
      ELSE
         DEltt(1) = TW - tws
      END IF
      DO i = TStop, 2, -1
         DEltt(i) = DEltt(i - 1)
      END DO
   END IF

   !     calculate storage of thermal energy in rchres
   RHeat = TW * VOl

END SUBROUTINE htrch


SUBROUTINE bedht2(Tw, Kmud, Kgrnd, Muddep, Tgrnd, Tmud, Tmuddt, Qbed)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute bed conduction heat flux using 2-interface model
   !     based on Caupp's and Brock's (1994) model of the Truckee.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Kmud
   REAL, INTENT(IN) :: Kgrnd
   REAL, INTENT(IN) :: Muddep
   REAL, INTENT(IN) :: Tgrnd
   REAL, INTENT(INOUT) :: Tmud
   REAL, INTENT(INOUT) :: Tmuddt
   REAL, INTENT(OUT) :: Qbed

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TW     - water temperature at current time (C)
   !     KMUD   - water-mud heat conductance coefficient (kcal/m2/C/ivl)
   !     KGRND  - ground-mud heat conductance coefficient (kcal/m2/C/ivl)
   !     MUDDEP - depth of mud (m)
   !     TGRND  - ground temperature (C)
   !     TMUD   - temperature of mud (C)
   !     TMUDDT - slope of mud temperature-time curve (C/ivl)
   !     QBED   - bed heat flux (kcal/m2/ivl)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: bedins, bflux, bthalf, cpr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + DUMMY VARIABLES + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     CPR = density * specific heat of water (and mud)
   !     CPR = 1 gm/cm3 * 1 kcal/kg/C * 1000 cm3.kg/m3/g = 1000 kcal/m3/C
   !     this model uses CPR for both water and mud, per Caupp
   cpr = 1000.0

   !     compute mud temperature at center of current time step;
   !     tmuddt is slope of mud temperature curve
   Tmud = Tmud + Tmuddt / 2.0

   !     compute heat flux between mud and water based on water
   !     temperature in last time step and mud temperature at center
   !     of current time step; BFLUX = kcal/m2/ivl;
   !     CMUD is the heat conductance coefficient (kcal/m2/C/ivl);
   !     it is an input parameter; Caupp uses 0.02 kcal/m2/C/s;
   !     WQRRS = 0.001; "Oldman River CMUD" = 0.014
   bflux = (Tmud - Tw) * Kmud

   !     compute a new mud temperature slope using heat flux and
   !     heat capacity of mud/water and depth ("thermal capacity") of mud
   Tmuddt = -bflux / cpr / Muddep

   !     mud temperature at center of time step
   bthalf = Tmud

   !     compute heat flux between ground and mud based on mud temperature
   !     at center of current time step and input ground temperature,
   !     which can be estimated by the mean annual air temperature;
   !     this flux will be used to compute mud temperature at end of
   !     current time step; the eqn. uses mud depth (m), CPR (kcal/m3/C),
   !     24 hr/day, and streambed thermal gradient (KGRND kcal/C/ivl/m3)
   !     to express heat flux (BEDINS) in units of C/ivl;
   !     depth of water is used in error; should be depth of mud, per Caupp
   !     (KGRND=0.1419 cal/C/hr/cm2 apparently assumes ground depth= 1 m ?)
   bedins = Kgrnd * (Tgrnd - Tmud) / Muddep / cpr

   !     compute the new mud temperature at end of current time step
   !     first, account for heat flux between water and mud
   !     second, account for heat flux between ground and mud
   Tmud = Tmud + Tmuddt / 2.0 + bedins

   !     compute heat flux between mud and water using mud temperature
   !     at center of time step and current water temperature;
   !     KMUD is the mud-water heat conductance coefficient (kcal/m2/C/ivl)
   Qbed = (bthalf - Tw) * Kmud

END SUBROUTINE bedht2


SUBROUTINE htprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_crhht, ONLY: &
         airtmp, &
         bflag, &
         datim, &
         dewtmp, &
         htcf2, &
         htcf3, &
         htcf4, &
         htif, &
         htst, &
         htwcnt, &
         messu, &
         msgfl, &
         nexits, &
         pflag, &
         rchno, &
         shadfg, &
         shdfac, &
         tw, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, calculate
   !     materials balance and print out results
   !     Note: local arrays have same dimensions as corresponding arrays
   !      in osv, except for dropping of dimension lev, where applicable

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HTRCH2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i2, i7, ix, j, jlen
   REAL, DIMENSION(13 + NExits) :: aprint
   CHARACTER(8), DIMENSION(2) :: ccflx2
   CHARACTER(8), DIMENSION(7) :: ccflx4
   CHARACTER(256), DIMENSION(13 + NExits) :: chead
   INTEGER, DIMENSION(13 + NExits) :: clen
   CHARACTER(1), DIMENSION(2) :: cstr
   INTEGER, DIMENSION(5) :: exdat
   REAL :: ffacta, ffactb, htdif, patmp, pdtmp, piflx, prht, prhts, pwtmp, sfacta, sfactb, xfacta
   REAL, DIMENSION(2) :: pcflx2
   REAL, DIMENSION(5) :: pcflx3
   REAL, DIMENSION(7) :: pcflx4
   CHARACTER(8) :: unitid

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
   i7 = 7

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   ccflx2(1) = "HTEXCH"
   ccflx2(2) = "ROHEAT"
   ccflx4(1) = "QTOTAL"
   ccflx4(2) = "QSOLAR"
   ccflx4(3) = "QLONGW"
   ccflx4(4) = "QEVAP"
   ccflx4(5) = "QCON"
   ccflx4(6) = "QPREC"
   ccflx4(7) = "QBED"

   !     assign values to parameters used for conversion from internal
   !     to external units
   IF (Unitfg == 1) THEN
      !       printout is in english system

      !       parameters for state variables with temperature units
      sfacta = 1.8
      sfactb = 32.0
      !       parameter for heat balance components (kcal/m2 or btu/ft2)
      xfacta = 0.369

      !       parameters for flux variables with entrained thermal
      !       energy units
      IF (UUnits == 1) THEN
         !         english to english
         ffacta = 112.37
         ffactb = 0.0
      ELSE
         !         metric to english
         ffacta = 3.97E03
         ffactb = 0.0
      END IF

   ELSE
      !       printout is in metric system

      !       parameters for state variables with temperature units
      sfacta = 1.0
      sfactb = 0.0
      !       parameter for heat balance components (kcal/m2 or btu/ft2)
      xfacta = 1.0

      !       parameters for flux variables with entrained thermal
      !       energy units
      IF (UUnits == 1) THEN
         !         english to metric
         ffacta = 28.32
         ffactb = 0.0
      ELSE
         !         metric to metric
         ffacta = 1.0E03
         ffactb = 0.0
      END IF

   END IF

   !     convert variables to external units

   !     Rchres-wide variables

   !     state variables
   patmp = AIrtmp * sfacta + sfactb
   pdtmp = DEwtmp * sfacta + sfactb
   pwtmp = TW * sfacta + sfactb

   !     inflow fluxes
   piflx = HTif(Lev) * ffacta

   !     storages
   prht = REAL(HTst(1) * ffacta + ffactb, KIND=KIND(prht))
   prhts = REAL(HTst(Lev) * ffacta + ffactb, KIND=KIND(prhts))

   !     computed fluxes
   CALL trnvec(i2, HTcf2(1, Lev), ffacta, ffactb, pcflx2)

   !       exit-specific variables
   IF (NExits > 1) CALL trnvec(NExits, HTcf3(1, Lev), ffacta, ffactb, pcflx3)

   !     atmospheric/bed heat balance components
   CALL trnvec(i7, HTcf4(1, Lev), xfacta, ffactb, pcflx4)

   !     do printout on unit printu
   IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** HTRCH ***")
      WRITE(Printu, 99002)
      99002 FORMAT(/, 3X, "STATE VARIABLES", 18X, "AIR    DEWPOINT", 7X, "WATER")

      IF (Unitfg == 1) THEN
         WRITE(Printu, 99003)
         99003 FORMAT(5X, "TEMPERATURES (DEG F)", 8X, "AIRTMP      DEWTMP", 10X, "TW")
      ELSE
         WRITE(Printu, 99004)
         99004 FORMAT(5X, "TEMPERATURES (DEG C)", 8X, "AIRTMP      DEWTMP", 10X, "TW")
      END IF
      WRITE(Printu, 99005) patmp, pdtmp, pwtmp
      99005 FORMAT(29X, 3(f10.1, 2X))

      IF (SHadfg == 1) THEN
         WRITE(Printu, 99016) SHdfac
         99016 FORMAT(/, 5X, "EFFECTIVE SHADE (-)", 5X, f10.3)
      END IF
   END IF
   IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
      acnt = acnt + 1
      aprint(acnt) = patmp
      chead(acnt) = "AIRTMP"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pdtmp
      chead(acnt) = "DEWTMP"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pwtmp
      chead(acnt) = "TW"
      clen(acnt) = len_trim(chead(acnt))
   END IF

   IF (NExits > 1) THEN
      IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
         WRITE(Printu, 99006)
         99006 FORMAT(/, 3X, "FLUXES", 25X, "TOTAL       ATMOS       TOTAL", &
               &"    INDIVIDUAL GATE OUTFLOWS (OHEAT)")
         IF (Unitfg == 1) THEN
            WRITE(Printu, 99007)(j, j = 1, NExits)
         ELSE
            WRITE(Printu, 99008)(j, j = 1, NExits)
         END IF
         WRITE(Printu, 99009)
         99009 FORMAT(34X, "IHEAT      HTEXCH      ROHEAT", 19X, "OHEAT")
         WRITE(Printu, 99010) piflx, pcflx2, (pcflx3(j), j = 1, NExits)
      END IF
      IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflx
         chead(acnt) = "IHEAT"
         clen(acnt) = len_trim(chead(acnt))
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcflx2(i)
            chead(acnt) = ccflx2(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = pcflx3(i)
            chead(acnt) = "OHEAT - EXIT-"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF

   ELSE
      !       single exit
      IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
         WRITE(Printu, 99011)
         99011 FORMAT(/, 3X, "FLUXES", 25X, "TOTAL       ATMOS       TOTAL")
         IF (Unitfg == 1) THEN
            WRITE(Printu, 99007)
         ELSE
            WRITE(Printu, 99008)
         END IF
         WRITE(Printu, 99012)
         99012 FORMAT(34X, "IHEAT      HTEXCH      ROHEAT")
         WRITE(Printu, 99010) piflx, pcflx2
      END IF
      IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
         acnt = acnt + 1
         aprint(acnt) = piflx
         chead(acnt) = "IHEAT"
         clen(acnt) = len_trim(chead(acnt))
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pcflx2(i)
            chead(acnt) = ccflx2(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF

   END IF

   !     atmospheric/bed heat balance components printout
   IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
      IF (Unitfg == 1) THEN
         WRITE(Printu, 99013)
         99013 FORMAT(/, 3X, "ATMOS/BED HEAT BALANCE COMPONENTS (BTU/FT2)", /, &
               &"     (POSITIVE INDICATES GAIN)")
      ELSE
         WRITE(Printu, 99014)
         99014 FORMAT(/, 3X, "ATMOS/BED HEAT BALANCE COMPONENTS (KCAL/M2)", /, &
               &"     (POSITIVE INDICATES GAIN)")
      END IF
      WRITE(Printu, 99015)
      99015 FORMAT(34X, "TOTAL       SOLAR    LONGWAVE            ", &
            &"    CONVECT/                     BED", /, 34X, &
            &" HEAT   RADIATION   RADIATION      EVAPOR", &
            "     CONDUCT      PRECIP     CONDUCT", &
            & /, 33X, "QTOTAL      QSOLAR      QLONGW       QEVAP", &
            &"        QCON       QPREC        QBED")
      WRITE(Printu, 99010)(pcflx4(j), j = 1, 7)
   END IF
   IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
      DO i = 1, 7
         acnt = acnt + 1
         aprint(acnt) = pcflx4(i)
         chead(acnt) = ccflx4(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   !     material balance check
   IF (Unitfg == 1) THEN
      !       english
      unitid = "     BTU"
   ELSE
      !       metric
      unitid = "    KCAL"
   END IF

   !     calculate net quantity of thermal energy entering rchres
   htdif = piflx + pcflx2(1) - pcflx2(2)
   j = 3
   CALL balchk(j, RChno, DAtim, MEssu, Printu, MSgfl, prhts, prht, piflx, htdif, unitid, i1, &
         & HTwcnt)

   IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(4) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'RCHRES  ',RCHNO,'HTRCH   ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "RCHRES  ", RChno, "HTRCH   ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(4) = -BFlag(4)
      END IF
      !       WRITE (BINU) I1,'RCHRES  ',RCHNO,'HTRCH   ',UNITFG,
      !    1               LEV,(EXDAT(J),J=1,5),(APRINT(J),J=1,ACNT)
      CALL binrec(Binu, "RCHRES  ", RChno, "HTRCH   ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99007 FORMAT(5X, "HEAT GAINS/LOSSES (BTU)     INFLOW        EXCH", "     OUTFLOW", 5I12)
   99008 FORMAT(5X, "HEAT GAINS/LOSSES (KCAL)    INFLOW        EXCH", "     OUTFLOW", 5I12)
   99010 FORMAT(29X, 8(1PE10.3, 2X))

END SUBROUTINE htprt


SUBROUTINE htrb
   USE hspf_scratch_crhht, ONLY: &
         athtfp, &
         htcf4, &
         htcf4x, &
         htexch, &
         iheat, &
         ivl1, &
         nexits, &
         oheat, &
         ohtfp, &
         rchtfp, &
         roheat, &
         rohtfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section htrch

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HTRCH2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (AThtfp >= 1) PAd(AThtfp + IVl1) = HTexch

   IF (ROhtfp >= 1) PAd(ROhtfp + IVl1) = ROheat

   IF (RChtfp >= 1) PAd(RChtfp + IVl1) = IHeat

   IF (NExits > 1) THEN
      DO i = 1, NExits
         IF (OHtfp(i) >= 1) PAd(OHtfp(i) + IVl1) = OHeat(i)
      END DO
   END IF

   !     handle atmospheric/bed heat balance components
   DO i = 1, 7
      IF (HTcf4x(i) >= 1) PAd(HTcf4x(i) + IVl1) = HTcf4(i, 1)
   END DO

END SUBROUTINE htrb


SUBROUTINE htrp
   USE hspf_scratch_crhht, ONLY: &
         airtfp, &
         airtmp, &
         ivl1, &
         shadfg, &
         shdfac, &
         shdfp, &
         tw, &
         twfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section htrch

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HTRCH2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     handle section htrch
   IF (TWfp >= 1) PAd(TWfp + IVl1) = TW
   IF (AIrtfp >= 1) PAd(AIrtfp + IVl1) = AIrtmp
   IF (SHadfg == 1 .AND. SHdfp >= 1) PAd(SHdfp + IVl1) = SHdfac

END SUBROUTINE htrp


SUBROUTINE htrst(Lev)
   USE hspf_scratch_crhht, ONLY: &
         htcf2, &
         htcf3, &
         htcf4, &
         htif, &
         htst, &
         nexits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux and state variables for module section htrch

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HTRCH2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i2, i7

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i7 = 7
   !     handle flux groups dealing with reach-wide variables
   HTif(Lev) = 0.0
   CALL setvec(i2, 0.0, HTcf2(1, Lev))

   !       handle flux groups dealing with individual exit gates
   IF (NExits > 1) CALL setvec(NExits, 0.0, HTcf3(1, Lev))

   !     keep present thermal storage in state variable used for
   !     material balance check
   HTst(Lev) = HTst(1)

   !     handle atmospheric/bed heat balance components
   CALL setvec(i7, 0.0, HTcf4(1, Lev))

END SUBROUTINE htrst


SUBROUTINE ratemp(Mprec, Delt, Lapse, Gatmp, Eldat, Hr, Airtmp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Correct air temperature for elevation difference between mean
   !     segment elevation and gage elevation

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Mprec
   REAL, INTENT(IN) :: Delt
   REAL, INTENT(IN), DIMENSION(24) :: Lapse
   REAL, INTENT(IN) :: Gatmp
   REAL, INTENT(IN) :: Eldat
   INTEGER, INTENT(IN) :: Hr
   REAL, INTENT(OUT) :: Airtmp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MPREC  - ???
   !     DELT   - simulation time interval in minutes
   !     LAPSE  - ???
   !     GATMP  - ???
   !     ELDAT  - ???
   !     HR     - ???
   !     AIRTMP - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: laps, prrat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + DUMMY VARIABLES + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     find precipitation rate during the interval; prrat is
   !     expressed in m/min

   prrat = Mprec / Delt
   IF (prrat > 2.0E-5) THEN
      !       use rain period lapse rate expressed as deg c/ft
      laps = 1.94E-03
   ELSE
      !       use dry period lapse rate expressed as deg c/ft
      laps = Lapse(Hr)
   END IF

   !     compute corrected air temperature for the end of the current
   !     interval; airtmp is expressed in degrees c
   Airtmp = Gatmp - laps * Eldat

END SUBROUTINE ratemp


SUBROUTINE htacc(Frmrow, Torow)
   USE hspf_scratch_crhht, ONLY: &
         htcf2, &
         htcf3, &
         htcf4, &
         htif, &
         nexits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes in module section htrch for printout

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HTRCH2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i2, i7

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i7 = 7

   !     handle flux groups dealing with reach-wide variables
   HTif(Torow) = HTif(Torow) + HTif(Frmrow)
   CALL accvec(i2, HTcf2(1, Frmrow), HTcf2(1, Torow))

   !       handle flux groups dealing with individual exit gates
   IF (NExits > 1) CALL accvec(NExits, HTcf3(1, Frmrow), HTcf3(1, Torow))

   !     handle atmospheric/bed heat balance components
   CALL accvec(i7, HTcf4(1, Frmrow), HTcf4(1, Torow))

END SUBROUTINE htacc
