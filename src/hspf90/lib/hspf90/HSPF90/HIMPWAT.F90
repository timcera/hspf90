SUBROUTINE piwatr(Outlev)
   USE hspf_scratch_ciliw, ONLY: &
         fsmsfg, &
         imps, &
         iwpm1, &
         iwpm3, &
         iwst1, &
         iwwcnt, &
         lsur, &
         messu, &
         nsur, &
         nsurm, &
         rets, &
         retsc, &
         retscm, &
         slsur, &
         smsfg, &
         surs, &
         uunits, &
         vnnfg, &
         vrsfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for iwater section of module implnd

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Outlev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OUTLEV - run interp output level

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWATER1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i1, i2, i4
   REAL, DIMENSION(4) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   IF (Outlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION IWATER")
   END IF

   !     warning message counter initialization
   IWwcnt(1) = 0

   !     initialize flag state variables
   SMsfg = 0
   FSmsfg = 0

   !     process values in table - type iwat-parm1
   i2 = 13
   i4 = 5
   CALL itable(i2, i1, i4, UUnits, IWpm1)

   !     process values in table - type iwat-parm2
   i2 = 14
   i4 = 4
   CALL rtable(i2, i1, i4, UUnits, rval)

   LSur = rval(1)
   SLsur = rval(2)
   NSur = rval(3)
   REtsc = rval(4)

   !     process values in table - type iwat-parm3
   i2 = 15
   i4 = 2
   CALL rtable(i2, i1, i4, UUnits, IWpm3)

   IF (VRsfg == 1) THEN
      !       get monthly retention storage capacity - table-type mon-retn
      i2 = 16
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, REtscm)
   END IF

   IF (VNnfg == 1) THEN
      !       get monthly values of manning's n - table-type mon-manning
      i2 = 17
      i4 = 12
      CALL rtable(i2, i1, i4, UUnits, NSurm)
   END IF

   !     initial conditions, process values in table-type iwat-state1
   i2 = 18
   i4 = 2
   CALL rtable(i2, i1, i4, UUnits, IWst1)

   !     total storage in the ils
   IMps = REts + SUrs

   IF (Outlev > 1) THEN
      !       end processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION IWATER")
   END IF

END SUBROUTINE piwatr


SUBROUTINE iwater
   USE hspf_scratch_ciliw, ONLY: &
         airtfg, &
         airtfp, &
         airtmp, &
         csnofg, &
         datim, &
         day, &
         dayfg, &
         dec, &
         delt60, &
         fsmsfg, &
         hrfg, &
         impev, &
         imps, &
         ivl1, &
         lsno, &
         lsur, &
         messu, &
         mon, &
         msgfl, &
         ndays, &
         nsur, &
         nsurm, &
         nxtmon, &
         pet, &
         petadj, &
         petifp, &
         petinp, &
         petmax, &
         petmin, &
         prec, &
         precfp, &
         rainf, &
         reto, &
         rets, &
         retsc, &
         retscm, &
         rnffp, &
         rtlifg, &
         rtopfg, &
         slifp, &
         slsur, &
         smsfg, &
         snocfp, &
         snocov, &
         snowfg, &
         src, &
         supy, &
         suri, &
         surli, &
         suro, &
         surs, &
         vnnfg, &
         vrsfg, &
         watdif, &
         watin, &
         wyfp, &
         wyield
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the water budget for an impervious land segment.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWATER2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flgval, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam
   REAL :: msupy, reti

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"IMPLND", "IWATER"/

   !  + + + EXTERNALS + + +
   EXTERNAL evretn, hreqts, iroute, retn

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get input PET
   !THJ      PETINP= PAD(PETIFP + IVL1)
   reqfg = 2
   tsnam = "PETINP"
   CALL hreqts(PEtifp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
         & msecnm, opfgnm, flgval, PEtinp)

   IF (CSnofg == 1) THEN
      !       snow is being considered - allow for it
      !       find the moisture supplied to retention storage
      !       rainf is rainfall in in./ivl. adjust for fraction of land
      !       segment covered by snow. wyield is the water yielded by the
      !       snowpack in in./ivl. it has already been adjusted to an
      !       effective yield over the entire land segment.

      !       get input time series
      IF (AIrtfg == 0) THEN
         !         get air temperature data
         !THJ          AIRTMP= PAD(AIRTFP + IVL1)
         reqfg = 5
         msecnm = "ATEMP "
         opfgnm = "CSNOFG"
         CALL hreqts(AIrtfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, CSnofg, AIrtmp)
         !         air temperatures, in degrees f, are available from
         !         section atemp
      END IF

      IF (SNowfg == 0) THEN
         !         get snow time series
         !thj          RAINF= PAD(RNFFP+ IVL1)
         reqfg = 5
         msecnm = "SNOW  "
         opfgnm = "CSNOFG"
         tsnam = "RAINF "
         CALL hreqts(RNffp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, CSnofg, RAinf)
         !thj          SNOCOV= PAD(SNOCFP+ IVL1)
         tsnam = "SNOCOV"
         CALL hreqts(SNocfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, CSnofg, SNocov)
         !thj        WYIELD= PAD(WYFP+ IVL1)
         tsnam = "WYIELD"
         CALL hreqts(WYfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, CSnofg, WYield)
         !         the above time series are available from snow
      END IF

      SUpy = RAinf * (1.0 - SNocov) + WYield

      IF (HRfg == 1) THEN
         !         it is time to recalculate intermittently computed numbers

         !         adjustment factor for input pet to account for snowcover
         PEtadj = (1.0 - SNocov)

         IF (AIrtmp < PEtmax) THEN
            !           adjustment factor may be reduced
            IF (AIrtmp < PEtmin) THEN
               !             pet is completely shut off
               PEtadj = 0.0
            ELSE IF (PEtadj > 0.5) THEN
               PEtadj = 0.5
            END IF

         END IF

         !         petadj remains unchanged

      END IF

      !       adjust input pet
      PEt = PEtinp * PEtadj

   ELSE
      !       snow is not being considered
      !       all precipitation is assumed to be rain;  therefore, the
      !       moisture supply is considered to be precipitation
      !THJ        PREC= PAD(PRECFP + IVL1)
      reqfg = 4
      tsnam = "PREC  "
      opfgnm = "CSNOFG"
      CALL hreqts(PRecfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, LSno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, CSnofg, PRec)
      SUpy = PRec
      PEt = PEtinp

   END IF

   !     get surface lateral inflow if any
   IF (SLifp > 0) THEN
      SUrli = PAd(SLifp + IVl1)
   ELSE
      SUrli = 0.0
   END IF

   IF (RTlifg == 1) THEN
      !       surface lateral inflow (if any) is subject to retention
      reti = SUpy + SUrli

      CALL retn(VRsfg, DAyfg, REtscm, reti, MOn, NXtmon, DAy, NDays, REtsc, REts, REto)

      SUri = REto

   ELSE
      !       surface lateral inflow (if any) is not subject to retention
      reti = SUpy

      CALL retn(VRsfg, DAyfg, REtscm, reti, MOn, NXtmon, DAy, NDays, REtsc, REts, REto)

      SUri = REto + SUrli

   END IF

   msupy = SUri + SUrs

   !     set flags which indicate whether or not there is any surface
   !     moisture supply and whether or not this is the first in a
   !     series of wet intervals

   IF (msupy > 0.0) THEN
      !       there is moisture on the surface

      IF (SMsfg == 0) THEN
         !         this is the first interval with surface moisture supply
         !         after one or more intervals with none
         FSmsfg = 1
      ELSE
         !         this is not the first wet interval
         FSmsfg = 0
      END IF

      !       there is surface moisture supply
      SMsfg = 1

   ELSE
      !       there is no surface moisture supply
      SMsfg = 0
      FSmsfg = 0

   END IF

   IF (SMsfg == 1) THEN
      !       there is surface moisture supply
      !       determine how much of the moisture supply runs off
      !       in one simulation interval
      CALL iroute(FSmsfg, DAyfg, msupy, SUri, VNnfg, NSurm, LSur, SLsur, RTopfg, DElt60, MOn, &
            & NXtmon, DAy, NDays, MEssu, MSgfl, LSno, NSur, SUrs, DEc, SRc, SUro)
   ELSE
      SUrs = 0.0
      SUro = 0.0
   END IF

   !     determine evaporation from retention storage
   CALL evretn(PEt, REts, IMpev)

   !     total input of water to the impervious land segment
   WAtin = SUpy + SUrli

   !     net input of water to the impervious segment
   WAtdif = WAtin - (SUro + IMpev)

   !     total moisture storage
   IMps = REts + SUrs

END SUBROUTINE iwater


SUBROUTINE evretn(Pet, Rets, Impev)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate evaporation from retention storage.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Pet
   REAL, INTENT(INOUT) :: Rets
   REAL, INTENT(INOUT) :: Impev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PET    - ???
   !     RETS   - ???
   !     IMPEV  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Rets <= 0.0) THEN
      !       there is no evaporation from retention storage
      Impev = 0.0
      !       there is something in retention storage to evaporate
   ELSE IF (Pet > Rets) THEN
      !         evaporation from retention storage is limited by
      !         quantity available
      Impev = Rets
      Rets = 0.0
   ELSE
      !         evaporation will not exhaust storage, so empty at potential
      Impev = Pet
      Rets = Rets - Impev
   END IF

END SUBROUTINE evretn


SUBROUTINE iroute(Fsmsfg, Dayfg, Msupy, Suri, Vnnfg, Nsurm, Lsur, Slsur, Rtopfg, Delt60, Mon, &
      & Nxtmon, Day, Ndays, Messu, Msgfl, Lsno, Nsur, Surs, Dec, Src, Suro)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine how much of the moisture supply (MSUPY) runs off
   !     in one simulation period.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fsmsfg
   INTEGER, INTENT(IN) :: Dayfg
   REAL, INTENT(IN) :: Msupy
   REAL, INTENT(IN) :: Suri
   INTEGER, INTENT(IN) :: Vnnfg
   REAL, INTENT(IN), DIMENSION(12) :: Nsurm
   REAL, INTENT(IN) :: Lsur
   REAL, INTENT(IN) :: Slsur
   INTEGER, INTENT(IN) :: Rtopfg
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Lsno
   REAL, INTENT(INOUT) :: Nsur
   REAL, INTENT(INOUT) :: Surs
   REAL, INTENT(INOUT) :: Dec
   REAL, INTENT(INOUT) :: Src
   REAL, INTENT(INOUT) :: Suro

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FSMSFG - ???
   !     DAYFG  - flag for first day or day change
   !     MSUPY  - ???
   !     SURI   - ???
   !     VNNFG  - ???
   !     NSURM  - ???
   !     LSUR   - ???
   !     SLSUR  - ???
   !     RTOPFG - ???
   !     DELT60 - simulation time interval in hours
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file
   !     LSNO   - line number in the opn sequence block of uci
   !     NSUR   - ???
   !     SURS   - ???
   !     DEC    - ???
   !     SRC    - ???
   !     SURO   - surface output

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: a1, change, dfact, dfsuro, dsuro, dterm, dummy, fact, ffact, fsuro, ratio, ssupr, &
         & sterm, surse, sursm, sursnw, tsuro
   INTEGER :: count, dumcnt, sclu, sgrp

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 323

   IF (Fsmsfg == 1 .OR. Dayfg == 1) THEN
      !       it is time to recompute any varying parameters

      !         mannings n is allowed to vary throughout the year
      !         interpolate for the daily value
      !         linearly interpolate nsur between two values from the
      !         monthly array nsurm(12)
      !         mannings n does not vary throughout the year
      !         nsur value has been supplied by the run interpreter
      IF (Vnnfg == 1) Nsur = dayval(Nsurm(Mon), Nsurm(Nxtmon), Day, Ndays)

      !       calculate parameters for routing surface runoff
      Dec = 0.00982 * (Nsur * Lsur / sqrt(Slsur))**0.6
      Src = 1020.0 * (sqrt(Slsur) / (Nsur * Lsur))
   END IF

   IF (Msupy <= 0.0002) THEN
      !       send what is on the overland flow plane straight to the
      !       channel
      Suro = Msupy
      Surs = 0.0
      !       something is worth routing on the surface
   ELSE IF (Rtopfg/=1) THEN
      !         do routing the new way
      !         estimate the rate of supply to the overland flow surface -
      !         in./hour
      ssupr = Suri / Delt60
      !         determine equilibrium depth for this supply rate
      surse = 0.0
      IF (ssupr > 0.0) surse = Dec * ssupr**0.6
      !         determine runoff by iteration - newton's method
      !         estimate the new surface storage
      sursnw = Msupy
      Suro = 0.0
      count = 0
      Loop_1_1: DO
         !         dountil relative error is small
         IF (ssupr > 0.0) THEN
            ratio = sursnw / surse
            IF (ratio <= 1.0) THEN
               !               flow is increasing
               fact = 1.0 + 0.6 * ratio**3
            ELSE
               fact = 1.6
            END IF
         ELSE
            !             ratio is arbitrarily large for supply rate <= 0
            ratio = 1.0E30
            fact = 1.6
         END IF

         !           coefficient in outflow equation
         a1 = Delt60 * Src * fact**1.667
         sterm = sursnw**1.667
         count = count + 1
         ffact = a1 * sterm
         fsuro = ffact - Suro
         dfact = -1.667 * ffact
         dfsuro = dfact / sursnw - 1.0
         IF (ratio <= 1.0) THEN
            !             additional term required in derivative wrt suro
            dterm = dfact / (fact * surse) * 1.8 * ratio**2
            dfsuro = dfsuro + dterm
         END IF
         dsuro = fsuro / dfsuro

         IF (count > 100) THEN
            !             error message -- didn't converge
            CALL omsti(Lsno)
            CALL omstr(surse)
            CALL omstr(Suro)
            CALL omstr(sursnw)
            CALL omstr(fsuro)
            CALL omstr(dfsuro)
            CALL omstr(dsuro)
            sgrp = 1
            dumcnt = 0
            CALL omsg(Messu, Msgfl, sclu, sgrp, dumcnt)
         END IF

         Suro = Suro - dsuro
         sursnw = Msupy - Suro
         change = abs(dsuro / Suro)
         IF (change < 0.01) THEN
            !         enddo
            Surs = sursnw
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE
      !         do routing the way it is done in arm, nps, and hspx
      !         estimate the rate of supply to the overland flow surface -
      !         in./ivl
      ssupr = Suri
      !         estimate the mean surface detention storage over the
      !         interval
      sursm = (Surs + Msupy) * 0.5

      !         estimate the equilibrium detention depth for this supply
      !         rate - surse
      IF (ssupr > 0.0) THEN
         !           preliminary estimate of surse
         dummy = Dec * ssupr**0.6

         IF (dummy > sursm) THEN
            !             flow is increasing
            surse = dummy
            dummy = sursm * (1.0 + 0.6 * (sursm / surse)**3)
         ELSE
            !             flow on surface is at equilibrium or receding
            dummy = sursm * 1.6
         END IF
      ELSE
         !           flow on the surface is receding - equilibrium detention is
         !           assumed equal to actual detention
         dummy = sursm * 1.6
      END IF

      tsuro = Delt60 * Src * dummy**1.67

      !         check the temporary calculation of surface outflow
      IF (tsuro > Msupy) THEN
         !           too much impervious surface runoff is estimated
         Suro = Msupy
         Surs = 0.0
      ELSE
         Suro = tsuro
         Surs = Msupy - Suro
      END IF
   END IF

END SUBROUTINE iroute


SUBROUTINE iwaacc(Frmrow, Torow)
   USE hspf_scratch_ciliw, ONLY: &
         iwcf1, &
         iwcf2, &
         iwif, &
         slifp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for section IWATER.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i2, i4

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i4 = 4

   !       lateral input flux is being considered and printed
   IF (SLifp > 0) IWif(Torow) = IWif(Torow) + IWif(Frmrow)

   CALL accvec(i4, IWcf1(1, Frmrow), IWcf1(1, Torow))

   CALL accvec(i2, IWcf2(1, Frmrow), IWcf2(1, Torow))

END SUBROUTINE iwaacc


SUBROUTINE iwaprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_ciliw, ONLY: &
         bflag, &
         csnofg, &
         datim, &
         iwcf1, &
         iwcf2, &
         iwif, &
         iwst1, &
         iwst2, &
         iwst3, &
         iwwcnt, &
         lsno, &
         messu, &
         msgfl, &
         pflag, &
         slifp
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, calculate
   !     water balance, and print out results.
   !     Note: local arrays have
   !     identical sizes and structures to the corresponding arrays in
   !     the OSV apart from dropping the dimension LEV for fluxes.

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i2, i4
   REAL, DIMENSION(12) :: aprint
   CHARACTER(8), DIMENSION(4) :: ccflx1
   CHARACTER(256), DIMENSION(12) :: chead
   INTEGER, DIMENSION(12) :: clen
   CHARACTER(8), DIMENSION(2) :: cstat1
   REAL :: dfacta, dfactb, piflx, pimps, pimpss
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(4) :: pcflx1
   REAL, DIMENSION(2) :: pcflx2, pstat1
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
   i4 = 4

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cstat1(1) = "RETS"
   cstat1(2) = "SURS"
   ccflx1(1) = "SUPY"
   ccflx1(2) = "SURO"
   ccflx1(3) = "PET"
   ccflx1(4) = "IMPEV"

   !     dimensionless variable does not need to be converted
   !     assign conversion constant for dimensional variables with
   !     depth units
   IF (Unitfg == 1) THEN
      !       english system
      dfacta = 1.0
   ELSE
      !       metric system
      dfacta = 25.4
   END IF

   dfactb = 0.0

   !     convert dimensional variables to external units

   !     segment-wide state variables
   CALL trnvec(i2, IWst1, dfacta, dfactb, pstat1)

   pimps = IWst3(1) * dfacta
   pimpss = IWst3(Lev) * dfacta

   !       lateral inflows are being handled
   IF (SLifp > 0) piflx = IWif(Lev) * dfacta

   !     computed fluxes
   CALL trnvec(i4, IWcf1(1, Lev), dfacta, dfactb, pcflx1)

   CALL trnvec(i2, IWcf2(1, Lev), dfacta, dfactb, pcflx2)

   IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** IWATER ***")
      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES", 14X, "RETN STOR SURF STOR")

      IF (CSnofg == 1) THEN
         WRITE(Printu, 99003)
         99003 FORMAT(37X, "RETS      SURS", 24X, "PETADJ")
      ELSE
         WRITE(Printu, 99004)
         99004 FORMAT(37X, "RETS      SURS")
      END IF

      IF (Unitfg == 1) THEN
         WRITE(Printu, 99005)
         99005 FORMAT(37X, "  IN        IN")
      ELSE
         WRITE(Printu, 99006)
         99006 FORMAT(37X, "  MM        MM")
      END IF
   END IF

   IF (CSnofg == 1) THEN
      IF (Printu > 0 .AND. PFlag(3) <= Lev) WRITE(Printu, 99007) pstat1, IWst2
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for direct access printout
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pstat1(i)
            chead(acnt) = cstat1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = IWst2
         chead(acnt) = "PETADJ"
         clen(acnt) = 6
      END IF
   ELSE
      IF (Printu > 0 .AND. PFlag(3) <= Lev) WRITE(Printu, 99007) pstat1
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for direct access printout
         DO i = 1, 2
            acnt = acnt + 1
            aprint(acnt) = pstat1(i)
            chead(acnt) = cstat1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     fluxes
   IF (SLifp > 0) THEN
      !       lateral inflow is considered
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99008)
         99008 FORMAT(/, "   FLUXES", 24X, "MOISTURE   OUTFLOW EVAP. POT", &
               &"    ACTUAL      LATERAL INFLOW")
         WRITE(Printu, 99009)
         99009 FORMAT(37X, "SUPY      SURO       PET     IMPEV", 15X, "SURLI")

         IF (Unitfg == 1) THEN
            WRITE(Printu, 99010)
            99010 FORMAT(31X, 4(8X, "IN"), 18X, "IN")
         ELSE
            WRITE(Printu, 99011)
            99011 FORMAT(31X, 4(8X, "MM"), 18X, "MM")
         END IF

         WRITE(Printu, 99012) pcflx1, piflx
      END IF
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for direct access printout
         DO i = 1, 4
            acnt = acnt + 1
            aprint(acnt) = pcflx1(i)
            chead(acnt) = ccflx1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
         acnt = acnt + 1
         aprint(acnt) = piflx
         chead(acnt) = "SURLI"
         clen(acnt) = 5
      END IF
   ELSE
      !       no lateral inflow considered
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         WRITE(Printu, 99013)
         99013 FORMAT(/, "   FLUXES", 24X, "MOISTURE   OUTFLOW EVAP. POT", "    ACTUAL")
         WRITE(Printu, 99014)
         99014 FORMAT(37X, "SUPY      SURO       PET     IMPEV")

         IF (Unitfg == 1) THEN
            WRITE(Printu, 99015)
            99015 FORMAT(31X, 4(8X, "IN"))
         ELSE
            WRITE(Printu, 99016)
            99016 FORMAT(31X, 4(8X, "MM"))
         END IF

         WRITE(Printu, 99012) pcflx1
      END IF
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         !         compile values for direct access printout
         DO i = 1, 4
            acnt = acnt + 1
            aprint(acnt) = pcflx1(i)
            chead(acnt) = ccflx1(i)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
   END IF

   !     water balance check and report

   IF (Unitfg == 1) THEN
      !       english
      unitid = "  INCHES"
   ELSE
      !       metric
      unitid = "      MM"
   END IF

   CALL balchk(i2, LSno, DAtim, MEssu, Printu, MSgfl, pimpss, pimps, pcflx2(1), pcflx2(2), unitid, &
         & i1, IWwcnt(1))

   IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(3) > 0) THEN
         !         at start of run, write the header
         !          WRITE (BINU) I0,'IMPLND  ',LSNO,'IWATER  ',
         !     1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "IMPLND  ", LSno, "IWATER  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(3) = -BFlag(3)
      END IF
      !        WRITE (BINU) I1,'IMPLND  ',LSNO,'IWATER  ',UNITFG,
      !     1               LEV,(EXDAT(I),I=1,5),(APRINT(I),I=1,ACNT)
      CALL binrec(Binu, "IMPLND  ", LSno, "IWATER  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99007 FORMAT(31X, f10.2, f10.2, 20X, f10.2)
   99012 FORMAT(31X, 2F10.3, 2F10.2, 10X, f10.3)

END SUBROUTINE iwaprt


SUBROUTINE iwarst(Lev)
   USE hspf_scratch_ciliw, ONLY: &
         iwcf1, &
         iwcf2, &
         iwif, &
         iwst3
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables
   !     used in material balance check for section IWATER.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i2, i4

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   i4 = 4
   !     handle flux groups containing segment-wide variables

   !     lateral input fluxes may be printed
   IWif(Lev) = 0.0

   CALL setvec(i4, 0.0, IWcf1(1, Lev))

   CALL setvec(i2, 0.0, IWcf2(1, Lev))

   !     keep present water storage in state variable used for
   !     material balance check
   IWst3(Lev) = IWst3(1)

END SUBROUTINE iwarst


SUBROUTINE iwatib
   USE hspf_scratch_ciliw, ONLY: &
         ievfp, &
         impev, &
         ivl1, &
         pet, &
         petfp, &
         sofp, &
         supy, &
         supyfp, &
         suri, &
         surifp, &
         suro
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section IWATER.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (SUpyfp >= 1) PAd(SUpyfp + IVl1) = SUpy

   IF (SUrifp >= 1) PAd(SUrifp + IVl1) = SUri

   IF (SOfp >= 1) PAd(SOfp + IVl1) = SUro

   IF (PEtfp >= 1) PAd(PEtfp + IVl1) = PEt

   IF (IEvfp >= 1) PAd(IEvfp + IVl1) = IMpev

END SUBROUTINE iwatib


SUBROUTINE iwatip
   USE hspf_scratch_ciliw, ONLY: &
         imps, &
         impsfp, &
         ivl1, &
         petadj, &
         petafp, &
         rets, &
         retsfp, &
         ssfp, &
         surs
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle section IWATER.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IWATER2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (REtsfp >= 1) PAd(REtsfp + IVl1) = REts

   IF (SSfp >= 1) PAd(SSfp + IVl1) = SUrs

   IF (IMpsfp >= 1) PAd(IMpsfp + IVl1) = IMps

   IF (PEtafp >= 1) PAd(PEtafp + IVl1) = PEtadj

END SUBROUTINE iwatip


SUBROUTINE retn(Vrsfg, Dayfg, Retscm, Reti, Mon, Nxtmon, Day, Ndays, Retsc, Rets, Reto)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate the retention of moisture by the impervious area.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Vrsfg
   INTEGER, INTENT(IN) :: Dayfg
   REAL, INTENT(IN), DIMENSION(12) :: Retscm
   REAL, INTENT(IN) :: Reti
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Nxtmon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   REAL, INTENT(INOUT) :: Retsc
   REAL, INTENT(INOUT) :: Rets
   REAL, INTENT(OUT) :: Reto

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VRSFG  - ???
   !     DAYFG  - flag for first day or day change
   !     RETSCM - ???
   !     RETI   - ???
   !     MON    - calendar month
   !     NXTMON - next calendar month
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month
   !     RETSC  - ???
   !     RETS   - ???
   !     RETO   - ???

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

   IF (Dayfg == 1) THEN
      !       it is the first interval of the day
      !         retention capacity is allowed to vary throughout the year
      !         interpolate for the daily value
      !         linearly interpolate retsc between two values from the
      !         monthly array retscm(12)
      !         retention capacity does not vary throughout the year
      !         retsc value has been supplied by the run interpreter
      IF (Vrsfg == 1) Retsc = dayval(Retscm(Mon), Retscm(Nxtmon), Day, Ndays)
   END IF

   !     add to retention storage
   Rets = Rets + Reti
   IF (Rets > Retsc) THEN
      !       there is outflow from retention storage
      Reto = Rets - Retsc
      Rets = Retsc
   ELSE
      Reto = 0.0
   END IF

END SUBROUTINE retn
