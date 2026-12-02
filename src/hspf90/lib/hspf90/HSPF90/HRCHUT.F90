SUBROUTINE padcal
   USE hspf_crintp_storage, ONLY: &
         outlev => crinv2_outlev
   USE hspf_scratch_crhad, ONLY: &
         crrat, &
         hydrfg, &
         messu, &
         uunits, &
         vol
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input to section adcalc of the rchres module

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION ADCALC1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i1, i16, i2
   REAL, DIMENSION(2) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i2 = 2
   i16 = 16
   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION ADCALC")
   END IF

   !     process value in table-type adcalc-data
   CALL rtable(i16, i1, i2, UUnits, rval)
   CRrat = rval(1)

   !     if section hydr is inactive, initial volume is handled
   !        in adcalc
   IF (HYdrfg == 0) VOl = rval(2)

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION ADCALC")
   END IF

END SUBROUTINE padcal


SUBROUTINE adcalc
   USE hspf_scratch_crhad, ONLY: &
         adfg, &
         crrat, &
         datim, &
         delts, &
         eovol, &
         erovol, &
         hydrfg, &
         ivl1, &
         ks, &
         messu, &
         msgfl, &
         nexits, &
         o, &
         ofp, &
         os, &
         rchno, &
         ro, &
         ros, &
         sovol, &
         srovol, &
         vol, &
         volfp, &
         vols
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Prepare to simulate advection of fully entrained constituents

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION ADCALC2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: msecnm, optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: cojs, js, rat, volsp
   INTEGER :: flgval, n, reqfg
   CHARACTER(6) :: opfgnm, tsnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam, msecnm/"RCHRES", "ADCALC", "HYDR  "/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (HYdrfg == 0) THEN
      !       read time series supplied by previous hydr simulation; hydr
      !       is inactive
      ROs = 0.0
      RO = 0.0

      reqfg = 3
      tsnam = "O     "
      DO n = 1, NExits
         OS(n) = O(n)
         !THJ          O(N) = PAD(OFP(N)+IVL1)
         tssub(1) = n
         CALL hreqts(OFp(n), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, flgval, O(n))
         ROs = ROs + OS(n)
         RO = RO + O(n)
      END DO
      tssub(1) = 1

      VOls = VOl
      !THJ        VOL = PAD(VOLFP+IVL1)
      reqfg = 3
      tsnam = "VOL   "
      CALL hreqts(VOlfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, volsp)
      VOl = volsp
      !       above time series are available from hydr
   END IF

   !     calculate weighting factors given to rate of outflow of
   !     constituents at start (js) and end (cojs) of interval,
   !     in calculating mean rate of outflow over the ivl

   IF (ADfg >= 1) THEN
      !brb    first use standard method of computing advective weighting

      IF (ROs > 0.0) THEN
         !         calculate ratio of volume to outflow volume; delts is the
         !         simulation interval in seconds

         rat = REAL(VOls / (ROs * DElts), KIND=KIND(rat))
         IF (rat < CRrat) THEN
            !           part of water in outflow volume entered control volume as
            !           inflow during same interval; hence, concentration of
            !           inflowing material will affect outflow concentration and
            !           js will be < 1.0
            js = rat / CRrat
         ELSE
            !           all water in outflow volume was contained in control volume
            !           at beginning of ivl; mean rate of outflow over ivl will be
            !           wholly dependent upon rate of outflow of constituents at
            !           start of ivl
            js = 1.0
         END IF
      ELSE
         !         reach/res has no outflow at start of ivl
         js = 0.0
      END IF

      !brb      use same weighting as used in flow routing i.e., JS= KS
      !brb      this was added 6/2010 by brb & pbd based on suggestion of
      !brb      Sen Bai of Tetra Tech - ASCE J. Hydrol. Engr., Vol.15, No.3, March, 2010
      IF (ADfg == 2 .AND. js > KS) js = KS
   END IF

   !     cojs is the complement of js
   cojs = 1.0 - js

   !     calculate weighted volumes of outflow at start of ivl (srovol),
   !     and end of ivl (erovol)
   SRovol = js * ROs * DElts
   ERovol = cojs * RO * DElts

   IF (NExits > 1) THEN
      !       determine weighted volume of outflow at start and end of ivl
      !       for each exit gate
      DO n = 1, NExits
         SOvol(n) = js * OS(n) * DElts
         EOvol(n) = cojs * O(n) * DElts
      END DO
   END IF

END SUBROUTINE adcalc


SUBROUTINE advect(Imat, Vols, Srovol, Vol, Erovol, Sovol, Eovol, Nexits, Conc, Romat, Omat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate advection of constituent totally entrained in water

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Imat
   REAL(KIND=REAL64), INTENT(IN) :: Vols
   REAL, INTENT(IN) :: Srovol
   REAL(KIND=REAL64), INTENT(IN) :: Vol
   REAL, INTENT(IN) :: Erovol
   REAL, INTENT(IN), DIMENSION(5) :: Sovol
   REAL, INTENT(IN), DIMENSION(5) :: Eovol
   INTEGER, INTENT(IN) :: Nexits
   REAL(KIND=REAL64), INTENT(INOUT) :: Conc
   REAL, INTENT(OUT) :: Romat
   REAL, INTENT(OUT), DIMENSION(5) :: Omat

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IMAT   - ???
   !     VOLS   - ???
   !     SROVOL - ???
   !     VOL    - volume of water in reach above bed
   !     EROVOL - ???
   !     SOVOL  - ???
   !     EOVOL  - ???
   !     NEXITS - number of exits from the operation
   !     CONC   - ???
   !     ROMAT  - ???
   !     OMAT   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: concs
   INTEGER :: n

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     save starting concentration value

   concs = Conc
   IF (Vol > 0.0) THEN
      !       reach/res contains water; perform advection normally

      !       calculate new concentration of material in reach/res based
      !       on quantity of material entering during interval (imat),
      !       weighted volume of outflow based on conditions at start of
      !       ivl (srovol), and weighted volume of outflow based on
      !       conditions at end of ivl (erovol)

      Conc = (Imat + concs * (Vols - Srovol)) / (Vol + Erovol)

      !       calculate total amount of material leaving reach/res during
      !       interval
      Romat = REAL(Srovol * concs + Erovol * Conc, KIND=KIND(Romat))

      IF (Nexits > 1) THEN
         !         calculate amount of material leaving through each exit gate;
         !         omat is expressed as qty.vol/l.ivl

         DO n = 1, Nexits
            Omat(n) = REAL(Sovol(n) * concs + Eovol(n) * Conc, KIND=KIND(Omat(n)))
         END DO

      END IF

   ELSE
      !       reach/res has gone dry during the interval; set conc equal to
      !       an undefined value
      Conc = -1.0E30

      !       calculate total amount of material leaving during interval;
      !       this is equal to material inflow + material initially present
      Romat = REAL(Imat + (concs * Vols), KIND=KIND(Romat))

      IF (Nexits > 1) THEN
         !         calculate amount of material leaving through each exit gate;
         !         omat is expressed as qty.vol/l.ivl

         DO n = 1, Nexits
            IF (Srovol > 0.0) THEN
               Omat(n) = (Sovol(n) / Srovol) * Romat
            ELSE IF (Erovol > 0.0) THEN
               Omat(n) = (Eovol(n) / Erovol) * Romat
            ELSE
               Omat(n) = 0.0
            END IF
         END DO

      END IF
   END IF

END SUBROUTINE advect


SUBROUTINE oxrea(Lkfg, Wind, Cforea, Avvele, Avdepe, Tcginv, Reamfg, Reak, Reakt, Expred, Exprev, &
      & Len, Delth, Tw, Delts, Delt60, Uunits, Korea)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate oxygen reaeration coefficient

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lkfg
   REAL, INTENT(IN) :: Wind
   REAL, INTENT(IN) :: Cforea
   REAL, INTENT(IN) :: Avvele
   REAL, INTENT(IN) :: Avdepe
   REAL, INTENT(IN) :: Tcginv
   INTEGER, INTENT(IN) :: Reamfg
   REAL, INTENT(INOUT) :: Reak
   REAL, INTENT(IN) :: Reakt
   REAL, INTENT(INOUT) :: Expred
   REAL, INTENT(INOUT) :: Exprev
   REAL, INTENT(IN) :: Len
   REAL, INTENT(IN) :: Delth
   REAL, INTENT(IN) :: Tw
   REAL, INTENT(IN) :: Delts
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Uunits
   REAL, INTENT(OUT) :: Korea

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LKFG   - ???
   !     WIND   - ???
   !     CFOREA - ???
   !     AVVELE - ???
   !     AVDEPE - ???
   !     TCGINV - ???
   !     REAMFG - ???
   !     REAK   - ???
   !     REAKT  - ???
   !     EXPRED - ???
   !     EXPREV - ???
   !     LEN    - ???
   !     DELTH  - ???
   !     TW     - water temperature in degrees C
   !     DELTS  - ???
   !     DELT60 - simulation time interval in hours
   !     UUNITS - system of units   1-english, 2-metric
   !     KOREA  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: delthe, flotim, lene, trandp, windf, windsp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Lkfg == 1) THEN
      !       this reach/res is a lake or reservoir

      !       calculate reaeration coefficient based on windspeed, surface
      !       area, and volume; windsp is windspeed in m/sec; wind is
      !       wind movement in m/ivl
      windsp = Wind / Delts

      IF (windsp > 6.0) THEN
         !         determine windspeed factor empirically
         windf = windsp * (-0.46 + 0.136 * windsp)
      ELSE
         !         assign value of 2.0 as windspeed factor
         windf = 2.0
      END IF
      !       calculate reaeration coefficient
      Korea = (0.032808 * windf * Cforea / Avdepe) * Delt60
      !       calculate reaeration coefficient for free-flowing reach

   ELSE IF (Reamfg == 1) THEN
      !         convert length and drop in energy line along length of
      !         rchres to english units, if necessary
      IF (Uunits == 2) THEN
         lene = Len * 3.28
         delthe = Delth * 3.28
      ELSE
         lene = Len
         delthe = Delth
      END IF

      !         calculate reaeration coefficient based on energy
      !         dissipation principles (tsivoglou method)
      IF ((abs(Avvele)) > 0.0) THEN
         flotim = lene / Avvele
         Korea = Reakt * (delthe / flotim) * (Tcginv**(Tw - 20.0)) * Delts
      ELSE
         Korea = 0.0
      END IF
   ELSE
      IF (Reamfg == 2) THEN
         !           calculate reaeration coefficient as a power function of
         !           average hydraulic depth and velocity; determine exponents
         !           to depth and velocity terms and assign value to reak
         IF (Avdepe <= 2.0) THEN
            !             use owen's formulation for reaeration
            Reak = 0.906
            Exprev = 0.67
            Expred = -1.85
         ELSE
            !             calculate transition depth; transition depth determines
            !             which method of calculation is used given the current
            !             velocity
            IF (Avvele < 1.7) THEN
               trandp = 0.0
            ELSE
               trandp = 0.4263 * (Avvele**2.9135)
            END IF

            IF ((Avdepe - trandp) <= 0.0) THEN
               !               use churchill's formulation for reaeration
               Reak = 0.484
               Exprev = 0.969
               Expred = -1.673
            ELSE
               !               use o'connor-dobbins formulation for reaeration
               Reak = 0.538
               Exprev = 0.5
               Expred = -1.5
            END IF
         END IF
         !           values for reak, exprev, and expred are input by user

      END IF

      !         calculate reaeration coefficient
      IF (Tw < 66) THEN
         Korea = Reak * (Avvele**Exprev) * (Avdepe**Expred) * (Tcginv**(Tw - 20.0)) * Delt60
      ELSE
         !           prevent numeric overflow when TW is extremely high
         Korea = 0.999
      END IF
   END IF

   IF (Korea > 1.0) Korea = 0.999

END SUBROUTINE oxrea
