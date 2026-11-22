SUBROUTINE prqual(Osvrec)
   USE iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Process input for the rqual sections of rchres application module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Osvrec

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OSVREC - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RQUAL1 + + +

   INCLUDE 'CRHRQ.INC'
   INCLUDE 'CRIN2.INC'
   INCLUDE 'CMPAD.INC'

   !  + + + SAVES + + +
   CHARACTER(4), DIMENSION(2), SAVE :: fluxid

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(1) :: benfgx
   INTEGER :: i1, i2, i4

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA fluxid/"LBS ", "KG  "/

   !  + + + EXTERNALS + + +
   EXTERNAL itable, pnutrx, poxrx, pphcar, pplank, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(/, " PROCESSING INPUT FOR SECTIONS OXRX, NUTRX, ", "PLANK, AND PHCARB")
   END IF

   !     table-type benth-flag
   benfgx(1) = BEnrfg
   i2 = 69
   i4 = 1
   CALL itable(i2, i1, i4, UUnits, benfgx)
   BEnrfg = benfgx(1)

   !     table-type scour-parms
   i2 = 70
   i4 = 2
   CALL rtable(i2, i1, i4, UUnits, SCrpm)
   IF (OUtlev > 1) WRITE(MEssu, 99004)

   !     flux id's
   READ(fluxid(1), 99001) RQflid(1)
   READ(fluxid(2), 99001) RQflid(2)

   CALL poxrx

   IF (OUtlev > 1) WRITE(MEssu, 99004)
   Osvrec = max(Osvrec, 40)

   IF (NUtfg > 0) THEN
      CALL pnutrx
      IF (OUtlev > 1) WRITE(MEssu, 99004)
      Osvrec = max(Osvrec, 42)
      IF (PLkfg > 0) THEN
         CALL pplank
         IF (OUtlev > 1) WRITE(MEssu, 99004)
         Osvrec = max(Osvrec, 44)
         IF (PHfg == 1) THEN
            CALL pphcar
            IF (OUtlev > 1) WRITE(MEssu, 99004)
            Osvrec = max(Osvrec, 45)
         END IF
      END IF
   END IF

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99003)
      99003 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTIONS OXRX, ", &
            "NUTRX, PLANK, AND PHCARB")
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a4)
   99004 FORMAT(" ", 132("-"))

END SUBROUTINE prqual


SUBROUTINE rqual
   USE iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Simulate constituents involved in biochemical transformations

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RQUAL2 + + +

   INCLUDE 'CRHRQ.INC'
   INCLUDE 'CMPAD.INC'

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: doxs, volsp
   INTEGER :: flgval, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"RCHRES", "RQUAL "/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts, nutrx, oxrx, phcarb, plank

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     volume, average depth, and average velocity of water in
   !     reach/res are obtained from inpad if module section hydr
   !     is inactive

   !     single precision version of vol
   volsp = VOl

   IF (HYdrfg == 0) THEN
      !THJ        AVDEP= PAD(AVDFP+IVL1)
      reqfg = 3
      msecnm = "HYDR  "
      tsnam = "AVDEP "
      CALL hreqts(AVdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AVdep)
      !THJ        AVVEL= PAD(AVVFP+IVL1)
      tsnam = "AVVEL "
      CALL hreqts(AVvfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AVvel)
   END IF

   !     convert average depth and average velocity to english units,
   !     if necessary

   IF (UUnits == 2) THEN
      AVdepe = AVdep * 3.28
      AVvele = AVvel * 3.28
   ELSE
      AVdepe = AVdep
      AVvele = AVvel
   END IF
   IF (AVdepe > 0.0) THEN
      !       define conversion factor from mg/m2 to mg/l; avdepe is in feet
      DEpcor = 3.28084E-3 / AVdepe
   ELSE
      DEpcor = -1.0E30
   END IF
   IF (BEnrfg == 1) THEN
      !       calculate scouring factor

      IF (AVvele > SCrvel) THEN
         SCrfac = SCrmul
      ELSE
         !         adjustment for scouring is not necessary
         SCrfac = 1.0
      END IF

   END IF

   !     temperature of water in reach/res is obtained from inpad
   !     if module section htrch is inactive
   IF (HTfg == 0) THEN
      !THJ        TW= PAD(TWFP + IVL1)
      reqfg = 3
      msecnm = "HTRCH "
      tsnam = "TW    "
      CALL hreqts(TWfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, TW)
      !       set undefined temp value to 20 degc
      IF (TW < -100.0) TW = 20.0
   END IF

   !     simulate primary do and bod balances
   CALL oxrx

   IF (NUtfg > 0) THEN
      !       simulate primary inorganic nitrogen and phosphorus balances
      CALL nutrx

      IF (PLkfg > 0) THEN
         !         simulate plankton populations and associated reactions
         CALL plank

         !           simulate ph and carbon species
         IF (PHfg == 1) CALL phcarb
      END IF
      !       update totals of nutrients
      RNo3 = NO3 * VOl
      RTam = TAm * VOl
      RNo2 = NO2 * VOl
      RPo4 = PO4 * VOl
      RNh4 = NH4 * VOl
      RNh3 = NH3 * VOl
      RRno3 = NO3 * VOl
      RRtam = TAm * VOl
      !         add adsorbed suspended nh4 to dissolved
      IF (ADnhfg == 1) RRtam = RRtam + RSnh4(4)
      RRno2 = NO2 * VOl
      RRpo4 = PO4 * VOl
      !         add adsorbed suspended po4 to dissolved
      IF (ADpofg == 1) RRpo4 = RRpo4 + RSpo4(4)
   END IF

   !     check do level; if dox exceeds user specified level of
   !     supersaturation, then release excess do to the atmosphere
   doxs = DOx
   IF (DOx > SUpsat * SAtdo) DOx = SUpsat * SAtdo
   REadox = REadox + (DOx - doxs) * volsp
   TOtdox = REadox + BOddox + BEndox + NItdox + PHydox + ZOodox + BAldox
   !     update dissolved totals and totals of nutrients
   RDox = DOx * VOl
   RBod = BOd * VOl

END SUBROUTINE rqual


SUBROUTINE benth(Dox, Anaer, Brcon, Scrfac, Depcor, Conc, Releas)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Simulate benthal release of constituent

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Dox
   REAL, INTENT(IN) :: Anaer
   REAL, INTENT(IN), DIMENSION(2) :: Brcon
   REAL, INTENT(IN) :: Scrfac
   REAL, INTENT(IN) :: Depcor
   REAL, INTENT(INOUT) :: Conc
   REAL, INTENT(OUT) :: Releas

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DOX    - dissolved oxygen concentration in mg/l
   !     ANAER  - ???
   !     BRCON  - ???
   !     SCRFAC - ???
   !     DEPCOR - ???
   !     CONC   - ???
   !     RELEAS - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Dox > Anaer) THEN
      !       assign aerobic release rate
      i = 1
   ELSE
      !       assign anaerobic release rate
      i = 2
   END IF

   !     calculate benthal release of constituent; release is a step
   !     function of aerobic/anaerobic conditions, and stream velocity;
   !     scrfac, the scouring factor dependent on stream velocity and
   !     depcor, the conversion factor from mg/m2 to mg/l, are both
   !     calculated in rqual; releas is expressed in mg/m2.ivl
   Releas = Brcon(i) * Scrfac * Depcor

   !     add release to constituent state variable
   Conc = Conc + Releas

END SUBROUTINE benth


SUBROUTINE decbal(Tamfg, Po4fg, Decnit, Decpo4, Tam, No3, Po4)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Perform materials balance for transformation from organic to
   !     inorganic material by decay in reach water

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tamfg
   INTEGER, INTENT(IN) :: Po4fg
   REAL, INTENT(IN) :: Decnit
   REAL, INTENT(IN) :: Decpo4
   REAL, INTENT(INOUT) :: Tam
   REAL, INTENT(INOUT) :: No3
   REAL, INTENT(INOUT) :: Po4

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TAMFG  - ???
   !     PO4FG  - ???
   !     DECNIT - ???
   !     DECPO4 - ???
   !     TAM    - total ammonia (nh3 + nh4) in mg n/l
   !     NO3    - dissolved nitrate concentration in mg/l
   !     PO4    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Tamfg/=0) THEN
      !       add nitrogen transformed to inorganic nitrogen by biomass
      !       decomposition to tam state variable
      Tam = Tam + Decnit
   ELSE
      !       add nitrogen transformed to inorganic nitrogen by biomass
      !       decomposition to no3 state variable
      No3 = No3 + Decnit
   END IF

   !       add phosphorus transformed to inorganic phosphorus by
   !       biomass decomposition to po4 state variable
   !       po4 is not simulated
   IF (Po4fg/=0) Po4 = Po4 + Decpo4

END SUBROUTINE decbal


SUBROUTINE sink(Vol, Avdepe, Kset, Conc, Snkmat)
   USE iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Calculate quantity of material settling out of the control
   !     volume; determine the change in concentration as a result of
   !     sinking

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Vol
   REAL, INTENT(IN) :: Avdepe
   REAL, INTENT(IN) :: Kset
   REAL(KIND=REAL64), INTENT(INOUT) :: Conc
   REAL, INTENT(OUT) :: Snkmat

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VOL    - volume of water in reach above bed
   !     AVDEPE - ???
   !     KSET   - ???
   !     CONC   - ???
   !     SNKMAT - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: snkout

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Kset > 0.0 .AND. Avdepe > 0.17) THEN
      !       calculate concentration change due to outgoing material;
      !       snkout is expressed in mass/liter/ivl; kset is expressed
      !       as ft/ivl and avdepe as feet

      IF (Kset < Avdepe) THEN
         !         calculate portion of material which settles out of the
         !         control volume during time step; snkout is expressed as
         !         mass/liter.ivl; conc is the concentration of material in
         !         the control volume
         snkout = Conc * (Kset / Avdepe)
      ELSE
         !         all material sinks out of control volume
         snkout = Conc
      END IF

      !       calculate remaining concentration of material in the control
      !       volume
      Conc = Conc - snkout

      !       find quantity of material that sinks out; units are
      !       mass.ft3/l.ivl in english system, and mass.m3/l.ivl in
      !       metric system
      Snkmat = snkout * Vol
   ELSE
      !       assume no settling occurs
      snkout = 0.0
      Snkmat = 0.0
   END IF

END SUBROUTINE sink
