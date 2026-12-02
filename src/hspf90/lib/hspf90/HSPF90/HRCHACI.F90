SUBROUTINE pacid
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         outlev => crinv2_outlev
   USE hspf_scratch_crhac, ONLY: &
         acconc, &
         acconv, &
         acecnt, &
         acflag, &
         acflx1, &
         acflx2, &
         acflx3, &
         acflxc, &
         acflxg, &
         acname, &
         acparm, &
         acph, &
         acstor, &
         acwcnt, &
         messu, &
         msgfl, &
         ncons, &
         ngqual, &
         numchm, &
         numcon, &
         numgql, &
         rchno, &
         uunits, &
         vol
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the input for section acidph

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, ix, iy, j, ncntmp, ngqtmp, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL acinit, itable, omsg, omsti, rtable, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION ACIDPH")
   END IF

   !     set error and warning message counters
   i = 10
   j = 0
   CALL zipi(i, j, ACecnt)
   i = 5
   CALL zipi(i, j, ACwcnt)

   !     table-type acid-flags
   ix = 121
   iy = 14
   CALL itable(ix, i1, iy, UUnits, ACflag)

   !     table-type acid-parms
   ix = 122
   iy = 7
   CALL rtable(ix, i1, iy, UUnits, ACparm)

   !     table-type acid-init
   ix = 123
   iy = 7
   CALL rtable(ix, i1, iy, UUnits, ACconc)

   !     initialize storages
   DO i = 1, 7
      ACstor(i, 1) = REAL(ACconc(i) * VOl, KIND=KIND(ACstor(i, 1)))
   END DO

   ACph = -log10(ACconc(5))

   !     initialize all computed fluxes
   DO i = 1, 7
      ACflx1(i, 1) = 0.0
      ACflx3(i, 1) = 0.0
      DO j = 1, 5
         ACflx2(j, i, 1) = 0.0
      END DO
   END DO

   DO i = 1, 10
      ACflxc(i, 1) = 0.0
   END DO

   DO i = 1, 3
      ACflxg(i, 1) = 0.0
   END DO

   !     initialize number of chemicals, cons, gquals, and names, and
   !     molecular weights
   CALL acinit(ACflag(2), NUmchm, NUmcon, NUmgql, ACname, ACconv)

   !     check number of chemicals, cons, and gquals
   ncntmp = NUmcon
   IF (NUmcon == 0) ncntmp = -999
   ngqtmp = NUmgql
   IF (NUmgql == 0) ngqtmp = -999

   IF (ncntmp > NCons .OR. ngqtmp > NGqual) THEN
      !       error - must simulate at least as many species in cons and gqual
      !       as are used in acidph section
      CALL omsti(RChno)
      CALL omsti(NUmcon)
      CALL omsti(NCons)
      CALL omsti(NUmgql)
      CALL omsti(NGqual)
      sclu = 351
      sgrp = 3
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION ACIDPH")
   END IF

END SUBROUTINE pacid


SUBROUTINE acinit(Imethod, Nchems, Ncons, Ngqls, Inames, Molwt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Initialize common block versions of number of chemicals, number
   !     of cons, number of gquals, chemical names, and molec wts

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Imethod
   INTEGER, INTENT(OUT) :: Nchems
   INTEGER, INTENT(OUT) :: Ncons
   INTEGER, INTENT(OUT) :: Ngqls
   INTEGER, INTENT(OUT), DIMENSION(7, 3) :: Inames
   REAL, INTENT(OUT), DIMENSION(7) :: Molwt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IMETHOD - method
   !     NCHEMS - number of chemical species
   !     NCONS  - number of CONServatives
   !     NGQLS  - number of GQUALs
   !     INAMES - chemical names
   !     MOLWT  - molecular weights of chemicals

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12), DIMENSION(7) :: cnames
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Imethod == 1 .OR. Imethod == 2 .OR. Imethod == 3) THEN
      Nchems = 7
      Ncons = 2
      Ngqls = 0
      cnames(1) = "  TOTAL AL+3"
      cnames(2) = "   FREE AL+3"
      cnames(3) = "  TOTAL FE+3"
      cnames(4) = "   FREE FE+3"
      cnames(5) = "          H+"
      cnames(6) = " TOT INORG C"
      cnames(7) = "  ALKALINITY"
      Molwt(1) = 26.98
      Molwt(2) = 26.98
      Molwt(3) = 55.85
      Molwt(4) = 55.85
      Molwt(5) = 1.008
      Molwt(6) = 12.01
      Molwt(7) = 50.04

   ELSE IF (Imethod == 4) THEN
      Nchems = 5
      Ncons = 1
      Ngqls = 0
      cnames(1) = "        Al+3"
      cnames(2) = "        Fe+3"
      cnames(3) = "        Mn+2"
      cnames(4) = "     ACIDITY"
      cnames(5) = "          H+"
      Molwt(1) = 26.98
      Molwt(2) = 55.85
      Molwt(3) = 54.94
      Molwt(4) = 50.04
      Molwt(5) = 1.008
   END IF

   DO i = 1, Nchems
      READ(cnames(i), 99001)(Inames(i, j), j = 1, 3)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(3A4)
   END DO

END SUBROUTINE acinit


SUBROUTINE acidph(Fstcal)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_scratch_crhac, ONLY: &
         acconc, &
         acconv, &
         acecnt, &
         acflag, &
         acflx1, &
         acflx2, &
         acflx3, &
         acinfl, &
         acinfp, &
         acparm, &
         acph, &
         acstor, &
         acwcnt, &
         avdep, &
         avdfp, &
         con, &
         datim, &
         eovol, &
         erovol, &
         htfg, &
         hydrfg, &
         ivl1, &
         messu, &
         msgfl, &
         nexits, &
         numchm, &
         rchno, &
         sovol, &
         srovol, &
         tw, &
         twfp, &
         uunits, &
         vol, &
         vols
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate acid-base chemistry of mine drainage-affected reaches

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fstcal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FSTCAL - flag indicating whether this is the first call to acidph

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: alfl, alkal, alkco2, alkfe, alkh2o, aloh, also4, co2, dacpm1, dacpm2, &
         dacpm4, &
         & dacpm5, dph, fefl, feoh, feso4, flfree, rkal1, rkal2, rkal3, rkal4, rkalf1, &
         & rkalf2, rkalf3, rkalf4, rkalf5, rkalf6, rkals1, rkals2, rkco21, rkco22, rkfe1, &
         & rkfe2, rkfe3, rkfe4, rkfef1, rkfef2, rkfef3, rkfes1, rkfes2, rkh2o, rkhco2, &
         & rksp, so4fre, twkelv
   REAL :: avdepe
   REAL(KIND=REAL64), DIMENSION(7) :: daccnc, daccns, dmolwt
   INTEGER :: flgval, i, inum, reqfg, sclu, sgrp
   CHARACTER(6) :: msecnm, opfgnm, tsnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam/"RCHRES", "ACIDPH"/

   !  + + + EXTERNALS + + +
   EXTERNAL accal1, accal2, accal3, accal4, acdata, advect, hreqts, omsg, omstd, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 351
   IF (Fstcal == 1) THEN
      !       check ratio of co2 to atmospheric co2
      IF (ACparm(1) <= 0.0 .OR. ACparm(1) > 2.0) THEN
         ACparm(1) = 1.0
         !         warn that ratio has been changed
         sgrp = 2
         CALL omstd(DAtim)
         CALL omsti(RChno)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ACwcnt(2))
      END IF
   END IF

   !     get average depth
   IF (HYdrfg == 0) THEN
      !       get depth from pad (input time series)
      !THJ        AVDEP= PAD(AVDFP + IVL1)
      reqfg = 3
      tsnam = "SAREA "
      msecnm = "HYDR  "
      CALL hreqts(AVdfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
            & msecnm, opfgnm, flgval, AVdep)
      !       get depth from section hydr
   END IF

   !     convert depth to english units
   IF (UUnits == 1) THEN
      !       english
      avdepe = AVdep
   ELSE
      !       metric to english
      avdepe = AVdep * 3.28
   END IF

   !     get inflows from pad - must convert to molar units
   DO i = 1, NUmchm
      IF (ACinfp(i) > 0) THEN
         ACinfl(i, 1) = PAd(ACinfp(i) + IVl1) / ACconv(i)
      ELSE
         ACinfl(i, 1) = 0.0
      END IF
   END DO

   !     advect all chemicals
   DO i = 1, NUmchm
      daccnc(i) = ACconc(i)
      CALL advect(ACinfl(i, 1), VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, daccnc(i), &
            & ACflx1(i, 1), ACflx2(1, i, 1))
      ACconc(i) = REAL(daccnc(i), KIND=KIND(ACconc(i)))
   END DO

   IF (VOl > 0.0) THEN
      !       water in reach, attempt to simulate processes

      !       get water temperature
      IF (HTfg/=0) THEN
         !         water temperature from section htrch
         twkelv = TW + 273.16
         !         water temperature is not simulated; get temperature from inpad
         !         or constant value from user
      ELSE IF (ACparm(3) <= 0.0) THEN
         !           check inpad for available data
         !THJ        TW= PAD(TWFP + IVL1)
         reqfg = 3
         tsnam = "TW    "
         msecnm = "HTRCH "
         CALL hreqts(TWfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, secnam, &
               & msecnm, opfgnm, flgval, TW)
         twkelv = TW + 273.16
      ELSE
         !           get user-specified temperature from input parameters
         twkelv = ACparm(3) + 273.16
      END IF

      !       check for sufficient water (at least 2 inches) in reach
      IF (avdepe > 0.17) THEN
         !         enough water to warrant simulation of chemical processes

         !         get constants used by all routines
         dacpm1 = ACparm(1)
         dacpm2 = ACparm(2)
         CALL acdata(twkelv, ACflag(2), ACflag(3), dacpm1, dacpm2, rksp, co2, rkhco2, rkh2o, &
               & rkco21, rkco22, rkal1, rkal2, rkal3, rkal4, rkals1, rkals2, rkalf1, rkalf2, &
               & rkalf3, rkalf4, rkalf5, rkalf6, rkfe1, rkfe2, rkfe3, rkfe4, rkfes1, rkfes2, &
               & rkfef1, rkfef2, rkfef3)

         !         assign double-precision versions of concs
         !         and save previous time step values
         DO i = 1, NUmchm
            daccns(i) = ACconc(i)
            daccnc(i) = ACconc(i)
            dmolwt(i) = ACconv(i)
         END DO

         !         call the simulation routines, depending on option flag
         IF (ACflag(2) == 1) THEN
            !           option 1: al(oh)3 (gibbsite) saturation and fe
            CALL accal1(daccns(1), daccns(3), COn(1), COn(2), co2, rkal1, rkal2, rkal3, rkal4, &
                  & rkals1, rkals2, rkalf1, rkalf2, rkalf3, rkalf4, rkalf5, rkalf6, rkfe1, &
                  & rkfe2, rkfe3, rkfe4, rkfes1, rkfes2, rkfef1, rkfef2, rkfef3, rkco21, &
                  & rkco22, rkh2o, rksp, twkelv, rkhco2, daccnc(5), dph, daccnc(2), aloh, &
                  & also4, alfl, daccnc(4), feoh, feso4, fefl, daccnc(7), alkh2o, alkco2, &
                  & alkal, alkfe, daccnc(6), flfree, so4fre, inum)

         ELSE IF (ACflag(2) == 2) THEN
            !           option 2: fe(oh)3 saturation and al
            CALL accal2(daccns(1), daccns(3), COn(1), COn(2), co2, rkal1, rkal2, rkal3, rkal4, &
                  & rkals1, rkals2, rkalf1, rkalf2, rkalf3, rkalf4, rkalf5, rkalf6, rkfe1, &
                  & rkfe2, rkfe3, rkfe4, rkfes1, rkfes2, rkfef1, rkfef2, rkfef3, rkco21, &
                  & rkco22, rkh2o, rksp, twkelv, rkhco2, daccnc(5), dph, daccnc(2), aloh, &
                  & also4, alfl, daccnc(4), feoh, feso4, fefl, daccnc(7), alkh2o, alkco2, &
                  & alkal, alkfe, daccnc(6), flfree, so4fre, inum)

         ELSE IF (ACflag(2) == 3) THEN
            !           option 3: no solid saturated and al and fe
            CALL accal3(daccns(1), daccns(3), COn(1), COn(2), daccns(7), co2, rkal1, rkal2, rkal3, &
                  & rkal4, rkals1, rkals2, rkalf1, rkalf2, rkalf3, rkalf4, rkalf5, rkalf6, &
                  & rkfe1, rkfe2, rkfe3, rkfe4, rkfes1, rkfes2, rkfef1, rkfef2, rkfef3, &
                  & rkco21, rkco22, rkh2o, twkelv, rkhco2, daccnc(5), dph, daccnc(2), aloh, &
                  & also4, alfl, daccnc(4), feoh, feso4, fefl, alkh2o, alkco2, alkal, alkfe, &
                  & daccnc(6), flfree, so4fre, inum)

         ELSE IF (ACflag(2) == 4) THEN
            !           option 4: WV method (Al, Fe, Mn, acidity, conductivity)
            dacpm4 = ACparm(4)
            dacpm5 = ACparm(5)
            CALL accal4(daccns(1), daccns(2), daccns(3), daccns(4), COn(1), dmolwt(1), dmolwt(2), &
                  & dmolwt(3), dacpm4, dacpm5, daccnc(5), dph, daccnc(1), daccnc(2), daccnc(3) &
                  & , daccnc(4))

         ELSE
            !           error no. 2, invalid value of acflag(2) (this is a fatal error)
            sgrp = 1
            CALL omstd(DAtim)
            CALL omsti(RChno)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ACecnt(2))

         END IF

         !         assign fluxes, storages, and real*4 concs
         DO i = 1, NUmchm
            ACflx3(i, 1) = REAL((daccnc(i) - daccns(i)) * VOl, KIND=KIND(ACflx3(i, 1)))
            ACstor(i, 1) = REAL(daccnc(i) * VOl, KIND=KIND(ACstor(i, 1)))
            ACconc(i) = REAL(daccnc(i), KIND=KIND(ACconc(i)))
         END DO
         ACph = REAL(dph, KIND=KIND(ACph))

      ELSE
         !         not enough water to warrant simulation of chemical processes
         !         fluxes set to zero
         DO i = 1, NUmchm
            ACstor(i, 1) = REAL(daccnc(i) * VOl, KIND=KIND(ACstor(i, 1)))
            ACconc(i) = REAL(daccnc(i), KIND=KIND(ACconc(i)))
            ACflx3(i, 1) = 0.0
         END DO
         ACph = REAL(-dlog10(daccnc(5)), KIND=KIND(ACph))
      END IF
   ELSE
      !       reach is dry, set concentrations, storages and fluxes appropriately
      DO i = 1, NUmchm
         ACconc(i) = -1.0E+30
         ACstor(i, 1) = 0.0
         ACflx3(i, 1) = 0.0
      END DO
      ACph = -1.0E+30
   END IF

END SUBROUTINE acidph


SUBROUTINE accal1(Total, Totfe, St, Ft, Co2, Rkal1, Rkal2, Rkal3, Rkal4, Rkals1, Rkals2, Rkalf1, &
      & Rkalf2, Rkalf3, Rkalf4, Rkalf5, Rkalf6, Rkfe1, Rkfe2, Rkfe3, Rkfe4, Rkfes1, &
      & Rkfes2, Rkfef1, Rkfef2, Rkfef3, Rkc1, Rkc2, Rkw, Rksp, Twkelv, Rkhco2, H, Ph, &
      & Alfree, Aloh, Als, Alf, Fefree, Feoh, Fes, Fef, Alk, Alkw, Alkc, Alkal, Alkfe, &
      & Tic, F1, S1, Inum)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate pH value based on total Al, Fe conc. and Gibbsite control

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Total
   REAL(KIND=REAL64), INTENT(IN) :: Totfe
   REAL(KIND=REAL64), INTENT(IN) :: St
   REAL(KIND=REAL64), INTENT(IN) :: Ft
   REAL(KIND=REAL64), INTENT(IN) :: Co2
   REAL(KIND=REAL64), INTENT(IN) :: Rkal1
   REAL(KIND=REAL64), INTENT(IN) :: Rkal2
   REAL(KIND=REAL64), INTENT(IN) :: Rkal3
   REAL(KIND=REAL64), INTENT(IN) :: Rkal4
   REAL(KIND=REAL64), INTENT(IN) :: Rkals1
   REAL(KIND=REAL64), INTENT(IN) :: Rkals2
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf1
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf2
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf3
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf4
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf5
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf6
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe1
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe2
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe3
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe4
   REAL(KIND=REAL64), INTENT(IN) :: Rkfes1
   REAL(KIND=REAL64), INTENT(IN) :: Rkfes2
   REAL(KIND=REAL64), INTENT(IN) :: Rkfef1
   REAL(KIND=REAL64), INTENT(IN) :: Rkfef2
   REAL(KIND=REAL64), INTENT(IN) :: Rkfef3
   REAL(KIND=REAL64), INTENT(IN) :: Rkc1
   REAL(KIND=REAL64), INTENT(IN) :: Rkc2
   REAL(KIND=REAL64), INTENT(IN) :: Rkw
   REAL(KIND=REAL64), INTENT(IN) :: Rksp
   REAL(KIND=REAL64), INTENT(IN) :: Twkelv
   REAL(KIND=REAL64), INTENT(IN) :: Rkhco2
   REAL(KIND=REAL64), INTENT(INOUT) :: H
   REAL(KIND=REAL64), INTENT(OUT) :: Ph
   REAL(KIND=REAL64), INTENT(OUT) :: Alfree
   REAL(KIND=REAL64), INTENT(OUT) :: Aloh
   REAL(KIND=REAL64), INTENT(OUT) :: Als
   REAL(KIND=REAL64), INTENT(OUT) :: Alf
   REAL(KIND=REAL64), INTENT(OUT) :: Fefree
   REAL(KIND=REAL64), INTENT(OUT) :: Feoh
   REAL(KIND=REAL64), INTENT(OUT) :: Fes
   REAL(KIND=REAL64), INTENT(OUT) :: Fef
   REAL(KIND=REAL64), INTENT(OUT) :: Alk
   REAL(KIND=REAL64), INTENT(OUT) :: Alkw
   REAL(KIND=REAL64), INTENT(OUT) :: Alkc
   REAL(KIND=REAL64), INTENT(OUT) :: Alkal
   REAL(KIND=REAL64), INTENT(OUT) :: Alkfe
   REAL(KIND=REAL64), INTENT(OUT) :: Tic
   REAL(KIND=REAL64), INTENT(OUT) :: F1
   REAL(KIND=REAL64), INTENT(OUT) :: S1
   INTEGER, INTENT(INOUT) :: Inum

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TOTAL  - ???
   !     TOTFE  - ???
   !     ST     - ???
   !     FT     - ???
   !     CO2    - ???
   !     RKAL1  - ???
   !     RKAL2  - ???
   !     RKAL3  - ???
   !     RKAL4  - ???
   !     RKALS1 - ???
   !     RKALS2 - ???
   !     RKALF1 - ???
   !     RKALF2 - ???
   !     RKALF3 - ???
   !     RKALF4 - ???
   !     RKALF5 - ???
   !     RKALF6 - ???
   !     RKFE1  - ???
   !     RKFE2  - ???
   !     RKFE3  - ???
   !     RKFE4  - ???
   !     RKFES1 - ???
   !     RKFES2 - ???
   !     RKFEF1 - ???
   !     RKFEF2 - ???
   !     RKFEF3 - ???
   !     RKC1   - ???
   !     RKC2   - ???
   !     RKW    - ???
   !     RKSP   - ???
   !     TWKELV - ???
   !     RKHCO2 - ???
   !     H      - ???
   !     PH     - ???
   !     ALFREE - ???
   !     ALOH   - ???
   !     ALS    - ???
   !     ALF    - ???
   !     FEFREE - ???
   !     FEOH   - ???
   !     FES    - ???
   !     FEF    - ???
   !     ALK    - ???
   !     ALKW   - ???
   !     ALKC   - ???
   !     ALKAL  - ???
   !     ALKFE  - ???
   !     TIC    - ???
   !     F1     - ???
   !     S1     - ???
   !     INUM   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: a, aal0, aal1, aal2, aal3, aal4, ac0, ac1, ac2, afe0, afe1, afe2, afe3, &
         afe4, &
         & altmax, b, c, d, e, ermax, ermin, error, f, fet, frtio1, frtio2, g, hmax, hmin, &
         & slope, slope1, srtio1, srtio2
   REAL(KIND=REAL64), DIMENSION(3) :: fetx
   INTEGER :: i, iter, max, min, nxx

   !  + + + FUNCTIONS + + +
   REAL(KIND=REAL64), EXTERNAL :: newton

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL conv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize parameters used in pH determining algorithm

   iter = 0
   min = 0
   max = 0
   hmin = 0.0
   hmax = 0.0
   ermin = 0.0
   ermax = 0.0

   Inum = 0

   !     set initial estimate of [H+]
   !       use previous value
   !       use ph=5
   IF (H <= 1.0D-14 .OR. H >= 1.0D-1) H = 10.0**(-5)

   !     compute free aluminum conc. based on Gibbsite mineral solubility
   100 Inum = Inum + 1
   Alfree = Rksp * (H / Rkw)**3

   !     Al(+3) __ aloh(+2) __ al(oh)2(+1) __ al(oh)3(0) __ al(oh)4(-)

   aal0 = 1.0D0 &
         / (1.0D0 + Rkal1 / H * (1.0D0 + Rkal2 / H * (1.0D0 + Rkal3 / H * (1.0D0 + Rkal4 / H))))
   aal1 = Rkal1 / H * aal0
   aal2 = Rkal2 / H * aal1
   aal3 = Rkal3 / H * aal2
   aal4 = Rkal4 / H * aal3

   !     Fe(+3) __ feoh(+2) __ fe(oh)2(+1) __ fe(oh)3(0) __ fe(oh)4(-)

   afe0 = 1.0D0 &
         / (1.0D0 + Rkfe1 / H * (1.0D0 + Rkfe2 / H * (1.0D0 + Rkfe3 / H * (1.0D0 + Rkfe4 / H))))
   afe1 = Rkfe1 / H * afe0
   afe2 = Rkfe2 / H * afe1
   afe3 = Rkfe3 / H * afe2
   afe4 = Rkfe4 / H * afe3

   fetx(1) = Totfe
   Loop_1_1: DO

      DO i = 1, 2
         frtio1 = 0.0
         frtio2 = 0.0
         srtio1 = 0.0
         srtio2 = 0.0
         fet = fetx(i)

         !       compute sulfate complexation
         IF (St > 0.0D0) THEN
            a = Rkals2 * Alfree + Rkfes2 * fet * afe0
            b = 1.0D0 + Rkals1 * Alfree + Rkfes1 * fet * afe0
            c = -St
            S1 = (-b + dsqrt(b * b - 4.0D0 * a * c)) / (2.0D0 * a)
            srtio1 = aal0 * (Rkals1 * S1 + Rkals2 * S1 * S1)
            srtio2 = afe0 * (Rkfes1 * S1 + Rkfes2 * S1 * S1)
         END IF

         !       compute fluoride complexation
         IF (Ft > 0.0D0) THEN
            a = -Ft
            b = 1.0D0 + Rkalf1 * Alfree + Rkfef1 * fet * afe0
            c = Rkalf2 * Alfree + Rkfef2 * fet * afe0
            d = Rkalf3 * Alfree + Rkfef3 * fet * afe0
            e = Rkalf4 * Alfree
            f = Rkalf5 * Alfree
            g = Rkalf6 * Alfree
            nxx = 6
            F1 = newton(nxx, Ft, a, b, c, d, e, f, g)
            frtio1 = aal0 &
                  * (Rkalf1 * F1 + Rkalf2 * F1**2.0D0 + Rkalf3 * F1**3.0D0 + Rkalf4 * F1**4.0D0 + &
                  & Rkalf5 * F1**5.0D0 + Rkalf6 * F1**6.0D0)
            frtio2 = afe0 * (Rkfef1 * F1 + Rkfef2 * F1**2.0D0 + Rkfef3 * F1**3.0D0)
         END IF

         fetx(i + 1) = Totfe / (1.0 + frtio2 + srtio2)

         IF (dabs((fetx(i + 1) - fetx(i)) / fetx(i)) < 0.001) EXIT Loop_1_1

      END DO

      slope1 = (fetx(3) - fetx(2)) / (fetx(2) - fetx(1))

      fetx(1) = fetx(3) + slope1 / (1.0 - slope1) * (fetx(3) - fetx(2))
   END DO Loop_1_1

   Fefree = fet * afe0
   Feoh = fet - Fefree
   Fef = fet * frtio2
   Fes = fet * srtio2
   Aloh = (Alfree / aal0) - Alfree
   Alf = (Alfree + Aloh) * frtio1
   Als = (Alfree + Aloh) * srtio1

   !     compute total aluminum concentration
   altmax = Aloh + Alf + Als + Alfree

   error = altmax - Total
   IF (dabs(error) <= 1.0D-8) THEN

      Ph = -dlog10(H)

      !     H2c03(*) __ hco3(-) __ co3(-2)

      ac0 = 1.0D0 / (1.0D0 + Rkc1 / H * (1.0D0 + Rkc2 / H))
      ac1 = Rkc1 / H * ac0
      ac2 = Rkc2 / H * ac1
      Tic = Co2 * (273.15 / Twkelv) * Rkhco2 / ac0

      !     compute components of alkalinity CO3--AL--H2O

      Alkc = (ac1 + 2.0D0 * ac2) * Tic
      Alkal = (4.0D0 * aal4 + 3.0D0 * aal3 + 2.0D0 * aal2 + aal1) * (Aloh + Alfree)
      Alkfe = (4.0D0 * afe4 + 3.0D0 * afe3 + 2.0D0 * afe2 + afe1) * fet
      Alkw = Rkw / H - H
      Alk = Alkc + Alkw + Alkal + Alkfe
   ELSE
      IF (min * max/=1) THEN
         IF (error < 0.0) THEN
            hmax = H
            ermax = error
            max = 1
            IF (min == 1) GOTO 150
            H = H * 2.0
         ELSE
            hmin = H
            ermin = error
            min = 1
            IF (max == 1) GOTO 150
            H = H * 0.5
         END IF
         GOTO 100
      END IF

      150 iter = iter + 1

      IF (iter <= 1) THEN
         slope = (ermax - ermin) / (hmax - hmin)
         H = hmax - ermax / slope
      ELSE
         CALL conv(hmin, hmax, ermin, ermax, error, H)
      END IF

      GOTO 100
   END IF

END SUBROUTINE accal1


SUBROUTINE accal2(Total, Totfe, St, Ft, Co2, Rkal1, Rkal2, Rkal3, Rkal4, Rkals1, Rkals2, Rkalf1, &
      & Rkalf2, Rkalf3, Rkalf4, Rkalf5, Rkalf6, Rkfe1, Rkfe2, Rkfe3, Rkfe4, Rkfes1, &
      & Rkfes2, Rkfef1, Rkfef2, Rkfef3, Rkc1, Rkc2, Rkw, Rksp, Twkelv, Rkhco2, H, Ph, &
      & Alfree, Aloh, Als, Alf, Fefree, Feoh, Fes, Fef, Alk, Alkw, Alkc, Alkal, Alkfe, &
      & Tic, F1, S1, Inum)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate pH value based on total Al, Fe conc. and Fe(OH)3 control

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Total
   REAL(KIND=REAL64), INTENT(IN) :: Totfe
   REAL(KIND=REAL64), INTENT(IN) :: St
   REAL(KIND=REAL64), INTENT(IN) :: Ft
   REAL(KIND=REAL64), INTENT(IN) :: Co2
   REAL(KIND=REAL64), INTENT(IN) :: Rkal1
   REAL(KIND=REAL64), INTENT(IN) :: Rkal2
   REAL(KIND=REAL64), INTENT(IN) :: Rkal3
   REAL(KIND=REAL64), INTENT(IN) :: Rkal4
   REAL(KIND=REAL64), INTENT(IN) :: Rkals1
   REAL(KIND=REAL64), INTENT(IN) :: Rkals2
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf1
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf2
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf3
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf4
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf5
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf6
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe1
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe2
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe3
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe4
   REAL(KIND=REAL64), INTENT(IN) :: Rkfes1
   REAL(KIND=REAL64), INTENT(IN) :: Rkfes2
   REAL(KIND=REAL64), INTENT(IN) :: Rkfef1
   REAL(KIND=REAL64), INTENT(IN) :: Rkfef2
   REAL(KIND=REAL64), INTENT(IN) :: Rkfef3
   REAL(KIND=REAL64), INTENT(IN) :: Rkc1
   REAL(KIND=REAL64), INTENT(IN) :: Rkc2
   REAL(KIND=REAL64), INTENT(IN) :: Rkw
   REAL(KIND=REAL64), INTENT(IN) :: Rksp
   REAL(KIND=REAL64), INTENT(IN) :: Twkelv
   REAL(KIND=REAL64), INTENT(IN) :: Rkhco2
   REAL(KIND=REAL64), INTENT(INOUT) :: H
   REAL(KIND=REAL64), INTENT(OUT) :: Ph
   REAL(KIND=REAL64), INTENT(OUT) :: Alfree
   REAL(KIND=REAL64), INTENT(OUT) :: Aloh
   REAL(KIND=REAL64), INTENT(OUT) :: Als
   REAL(KIND=REAL64), INTENT(OUT) :: Alf
   REAL(KIND=REAL64), INTENT(OUT) :: Fefree
   REAL(KIND=REAL64), INTENT(OUT) :: Feoh
   REAL(KIND=REAL64), INTENT(OUT) :: Fes
   REAL(KIND=REAL64), INTENT(OUT) :: Fef
   REAL(KIND=REAL64), INTENT(OUT) :: Alk
   REAL(KIND=REAL64), INTENT(OUT) :: Alkw
   REAL(KIND=REAL64), INTENT(OUT) :: Alkc
   REAL(KIND=REAL64), INTENT(OUT) :: Alkal
   REAL(KIND=REAL64), INTENT(OUT) :: Alkfe
   REAL(KIND=REAL64), INTENT(OUT) :: Tic
   REAL(KIND=REAL64), INTENT(OUT) :: F1
   REAL(KIND=REAL64), INTENT(OUT) :: S1
   INTEGER, INTENT(OUT) :: Inum

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TOTAL  - ???
   !     TOTFE  - ???
   !     ST     - ???
   !     FT     - ???
   !     CO2    - ???
   !     RKAL1  - ???
   !     RKAL2  - ???
   !     RKAL3  - ???
   !     RKAL4  - ???
   !     RKALS1 - ???
   !     RKALS2 - ???
   !     RKALF1 - ???
   !     RKALF2 - ???
   !     RKALF3 - ???
   !     RKALF4 - ???
   !     RKALF5 - ???
   !     RKALF6 - ???
   !     RKFE1  - ???
   !     RKFE2  - ???
   !     RKFE3  - ???
   !     RKFE4  - ???
   !     RKFES1 - ???
   !     RKFES2 - ???
   !     RKFEF1 - ???
   !     RKFEF2 - ???
   !     RKFEF3 - ???
   !     RKC1   - ???
   !     RKC2   - ???
   !     RKW    - ???
   !     RKSP   - ???
   !     TWKELV - ???
   !     RKHCO2 - ???
   !     H      - ???
   !     PH     - ???
   !     ALFREE - ???
   !     ALOH   - ???
   !     ALS    - ???
   !     ALF    - ???
   !     FEFREE - ???
   !     FEOH   - ???
   !     FES    - ???
   !     FEF    - ???
   !     ALK    - ???
   !     ALKW   - ???
   !     ALKC   - ???
   !     ALKAL  - ???
   !     ALKFE  - ???
   !     TIC    - ???
   !     F1     - ???
   !     S1     - ???
   !     INUM   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: a, aal0, aal1, aal2, aal3, aal4, ac0, ac1, ac2, afe0, afe1, afe2, afe3, &
         afe4, &
         & alt, b, c, d, e, ermax, ermin, error, f, fetmax, frtio1, frtio2, g, hmax, hmin, &
         & slope, slope1, srtio1, srtio2
   REAL(KIND=REAL64), DIMENSION(3) :: altx
   INTEGER :: i, iter, max, min, nxx

   !  + + + FUNCTIONS + + +
   REAL(KIND=REAL64), EXTERNAL :: newton

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL conv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize parameters used in pH determining algorithm

   iter = 0
   min = 0
   max = 0
   hmin = 0.0
   hmax = 0.0
   ermin = 0.0
   ermax = 0.0

   Inum = 0

   !     set initial estimate of [H+]
   !       use previous h
   !       use ph = 5
   IF (H <= 1.0D-14 .OR. H >= 1.0D-1) H = 10.0**(-5)

   !     compute free Aluminum conc. based on Gibbsite mineral solubility
   100 Inum = Inum + 1
   Fefree = 10.0**(Rksp) * H**3

   !     Al(+3) __ aloh(+2) __ al(oh)2(+1) __ al(oh)3(0) __ al(oh)4(-)

   aal0 = 1.0D0 &
         / (1.0D0 + Rkal1 / H * (1.0D0 + Rkal2 / H * (1.0D0 + Rkal3 / H * (1.0D0 + Rkal4 / H))))
   aal1 = Rkal1 / H * aal0
   aal2 = Rkal2 / H * aal1
   aal3 = Rkal3 / H * aal2
   aal4 = Rkal4 / H * aal3

   !     Fe(+3) __ feoh(+2) __ fe(oh)2(+1) __ fe(oh)3(0) __ fe(oh)4(-)

   afe0 = 1.0D0 &
         / (1.0D0 + Rkfe1 / H * (1.0D0 + Rkfe2 / H * (1.0D0 + Rkfe3 / H * (1.0D0 + Rkfe4 / H))))
   afe1 = Rkfe1 / H * afe0
   afe2 = Rkfe2 / H * afe1
   afe3 = Rkfe3 / H * afe2
   afe4 = Rkfe4 / H * afe3

   altx(1) = Total
   Loop_1_1: DO

      DO i = 1, 2
         frtio1 = 0.0
         frtio2 = 0.0
         srtio1 = 0.0
         srtio2 = 0.0
         alt = altx(i)

         !       compute sulfate complexation
         IF (St > 0.0D0) THEN
            a = Rkals2 * alt * aal0 + Rkfes2 * Fefree
            b = 1.0D0 + Rkals1 * alt * aal0 + Rkfes1 * Fefree
            c = -St
            S1 = (-b + dsqrt(b * b - 4.0D0 * a * c)) / (2.0D0 * a)
            srtio1 = aal0 * (Rkals1 * S1 + Rkals2 * S1 * S1)
            srtio2 = afe0 * (Rkfes1 * S1 + Rkfes2 * S1 * S1)
         END IF

         !       compute fluoride complexation
         IF (Ft > 0.0D0) THEN
            a = -Ft
            b = 1.0D0 + Rkalf1 * alt * aal0 + Rkfef1 * Fefree
            c = Rkalf2 * alt * aal0 + Rkfef2 * Fefree
            d = Rkalf3 * alt * aal0 + Rkfef3 * Fefree
            e = Rkalf4 * alt * aal0
            f = Rkalf5 * alt * aal0
            g = Rkalf6 * alt * aal0
            nxx = 6
            F1 = newton(nxx, Ft, a, b, c, d, e, f, g)
            frtio1 = aal0 &
                  * (Rkalf1 * F1 + Rkalf2 * F1**2.0D0 + Rkalf3 * F1**3.0D0 + Rkalf4 * F1**4.0D0 + &
                  & Rkalf5 * F1**5.0D0 + Rkalf6 * F1**6.0D0)
            frtio2 = afe0 * (Rkfef1 * F1 + Rkfef2 * F1**2.0D0 + Rkfef3 * F1**3.0D0)
         END IF

         altx(i + 1) = Total / (1.0 + frtio1 + srtio1)

         IF (dabs((altx(i + 1) - altx(i)) / altx(i)) < 0.001) EXIT Loop_1_1

      END DO

      slope1 = (altx(3) - altx(2)) / (altx(2) - altx(1))

      altx(1) = altx(3) + slope1 / (1.0 - slope1) * (altx(3) - altx(2))
   END DO Loop_1_1

   Feoh = (Fefree / afe0) - Fefree
   Fef = (Fefree + Feoh) * frtio2
   Fes = (Fefree + Feoh) * srtio2
   Alfree = alt * aal0
   Aloh = alt - Alfree
   Alf = alt * frtio1
   Als = alt * srtio1

   !     compute total aluminum concentration
   fetmax = Feoh + Fef + Fes + Fefree

   error = fetmax - Totfe
   IF (dabs(error) <= 1.0D-8) THEN

      Ph = -dlog10(H)

      !     H2c03(*) __ hco3(-) __ co3(-2)
      ac0 = 1.0D0 / (1.0D0 + Rkc1 / H * (1.0D0 + Rkc2 / H))
      ac1 = Rkc1 / H * ac0
      ac2 = Rkc2 / H * ac1
      Tic = Co2 * (273.15 / Twkelv) * Rkhco2 / ac0

      !     compute components of alkalinity CO3--AL--H2O
      Alkc = (ac1 + 2.0D0 * ac2) * Tic
      Alkal = (4.0D0 * aal4 + 3.0D0 * aal3 + 2.0D0 * aal2 + aal1) * (Aloh + Alfree)
      Alkfe = (4.0D0 * afe4 + 3.0D0 * afe3 + 2.0D0 * afe2 + afe1) * (Feoh + Fefree)
      Alkw = Rkw / H - H
      Alk = Alkc + Alkw + Alkal + Alkfe
   ELSE
      IF (min * max/=1) THEN
         IF (error < 0.0) THEN
            hmax = H
            ermax = error
            max = 1
            IF (min == 1) GOTO 150
            H = H * 2.0
         ELSE
            hmin = H
            ermin = error
            min = 1
            IF (max == 1) GOTO 150
            H = H * 0.5
         END IF
         GOTO 100
      END IF

      150 iter = iter + 1

      IF (iter <= 1) THEN
         slope = (ermax - ermin) / (hmax - hmin)
         H = hmax - ermax / slope
      ELSE
         CALL conv(hmin, hmax, ermin, ermax, error, H)
      END IF

      GOTO 100
   END IF

END SUBROUTINE accal2


SUBROUTINE accal3(Total, Totfe, St, Ft, Alk, Co2, Rkal1, Rkal2, Rkal3, Rkal4, Rkals1, Rkals2, &
      & Rkalf1, Rkalf2, Rkalf3, Rkalf4, Rkalf5, Rkalf6, Rkfe1, Rkfe2, Rkfe3, Rkfe4, &
      & Rkfes1, Rkfes2, Rkfef1, Rkfef2, Rkfef3, Rkc1, Rkc2, Rkw, Twkelv, Rkhco2, H, Ph, &
      & Alfree, Aloh, Als, Alf, Fefree, Feoh, Fes, Fef, Alkw, Alkc, Alkal, Alkfe, Tic, &
      & F1, S1, Inum)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Estimate pH value based on total Al and Fe concs. and alkalinity

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Total
   REAL(KIND=REAL64), INTENT(IN) :: Totfe
   REAL(KIND=REAL64), INTENT(IN) :: St
   REAL(KIND=REAL64), INTENT(IN) :: Ft
   REAL(KIND=REAL64), INTENT(IN) :: Alk
   REAL(KIND=REAL64), INTENT(IN) :: Co2
   REAL(KIND=REAL64), INTENT(IN) :: Rkal1
   REAL(KIND=REAL64), INTENT(IN) :: Rkal2
   REAL(KIND=REAL64), INTENT(IN) :: Rkal3
   REAL(KIND=REAL64), INTENT(IN) :: Rkal4
   REAL(KIND=REAL64), INTENT(IN) :: Rkals1
   REAL(KIND=REAL64), INTENT(IN) :: Rkals2
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf1
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf2
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf3
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf4
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf5
   REAL(KIND=REAL64), INTENT(IN) :: Rkalf6
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe1
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe2
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe3
   REAL(KIND=REAL64), INTENT(IN) :: Rkfe4
   REAL(KIND=REAL64), INTENT(IN) :: Rkfes1
   REAL(KIND=REAL64), INTENT(IN) :: Rkfes2
   REAL(KIND=REAL64), INTENT(IN) :: Rkfef1
   REAL(KIND=REAL64), INTENT(IN) :: Rkfef2
   REAL(KIND=REAL64), INTENT(IN) :: Rkfef3
   REAL(KIND=REAL64), INTENT(IN) :: Rkc1
   REAL(KIND=REAL64), INTENT(IN) :: Rkc2
   REAL(KIND=REAL64), INTENT(IN) :: Rkw
   REAL(KIND=REAL64), INTENT(IN) :: Twkelv
   REAL(KIND=REAL64), INTENT(IN) :: Rkhco2
   REAL(KIND=REAL64), INTENT(INOUT) :: H
   REAL(KIND=REAL64), INTENT(OUT) :: Ph
   REAL(KIND=REAL64), INTENT(OUT) :: Alfree
   REAL(KIND=REAL64), INTENT(OUT) :: Aloh
   REAL(KIND=REAL64), INTENT(OUT) :: Als
   REAL(KIND=REAL64), INTENT(OUT) :: Alf
   REAL(KIND=REAL64), INTENT(OUT) :: Fefree
   REAL(KIND=REAL64), INTENT(OUT) :: Feoh
   REAL(KIND=REAL64), INTENT(OUT) :: Fes
   REAL(KIND=REAL64), INTENT(OUT) :: Fef
   REAL(KIND=REAL64), INTENT(OUT) :: Alkw
   REAL(KIND=REAL64), INTENT(OUT) :: Alkc
   REAL(KIND=REAL64), INTENT(OUT) :: Alkal
   REAL(KIND=REAL64), INTENT(OUT) :: Alkfe
   REAL(KIND=REAL64), INTENT(OUT) :: Tic
   REAL(KIND=REAL64), INTENT(OUT) :: F1
   REAL(KIND=REAL64), INTENT(OUT) :: S1
   INTEGER, INTENT(OUT) :: Inum

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TOTAL  - ???
   !     TOTFE  - ???
   !     ST     - ???
   !     FT     - ???
   !     ALK    - ???
   !     CO2    - ???
   !     RKAL1  - ???
   !     RKAL2  - ???
   !     RKAL3  - ???
   !     RKAL4  - ???
   !     RKALS1 - ???
   !     RKALS2 - ???
   !     RKALF1 - ???
   !     RKALF2 - ???
   !     RKALF3 - ???
   !     RKALF4 - ???
   !     RKALF5 - ???
   !     RKALF6 - ???
   !     RKFE1  - ???
   !     RKFE2  - ???
   !     RKFE3  - ???
   !     RKFE4  - ???
   !     RKFES1 - ???
   !     RKFES2 - ???
   !     RKFEF1 - ???
   !     RKFEF2 - ???
   !     RKFEF3 - ???
   !     RKC1   - ???
   !     RKC2   - ???
   !     RKW    - ???
   !     TWKELV - ???
   !     RKHCO2 - ???
   !     H      - ???
   !     PH     - ???
   !     ALFREE - ???
   !     ALOH   - ???
   !     ALS    - ???
   !     ALF    - ???
   !     FEFREE - ???
   !     FEOH   - ???
   !     FES    - ???
   !     FEF    - ???
   !     ALKW   - ???
   !     ALKC   - ???
   !     ALKAL  - ???
   !     ALKFE  - ???
   !     TIC    - ???
   !     F1     - ???
   !     S1     - ???
   !     INUM   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: a, aal0, aal1, aal2, aal3, aal4, ac0, ac1, ac2, afe0, afe1, afe2, afe3, &
         afe4, &
         & alkt, alt1, b, c, d, e, ermax, ermin, error, f, fet1, frtio1, frtio2, g, hmax, &
         & hmin, slope, slope1, slope2, srtio1, srtio2
   REAL(KIND=REAL64), DIMENSION(3) :: altx, fetx
   INTEGER :: i, iter, max, min, nxx

   !  + + + FUNCTIONS + + +
   REAL(KIND=REAL64), EXTERNAL :: newton

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL conv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize parameters used in pH determining algorithm

   iter = 0
   min = 0
   max = 0
   hmin = 0.0
   hmax = 0.0
   ermin = 0.0
   ermax = 0.0

   Inum = 0

   !     set initial estimate of [H+]
   !       use previous ph
   !       use ph = 5
   IF (H <= 1.0D-14 .OR. H >= 1.0D-1) H = 10.0**(-5)

   100 Inum = Inum + 1

   !     Al(+3) __ aloh(+2) __ al(oh)2(+1) __ al(oh)3(0) __ al(oh)4(-)

   aal0 = 1.0D0 &
         / (1.0D0 + Rkal1 / H * (1.0D0 + Rkal2 / H * (1.0D0 + Rkal3 / H * (1.0D0 + Rkal4 / H))))
   aal1 = Rkal1 / H * aal0
   aal2 = Rkal2 / H * aal1
   aal3 = Rkal3 / H * aal2
   aal4 = Rkal4 / H * aal3

   !     Fe(+3) __ feoh(+2) __ fe(oh)2(+1) __ fe(oh)3(0) __ fe(oh)4(-)

   afe0 = 1.0D0 &
         / (1.0D0 + Rkfe1 / H * (1.0D0 + Rkfe2 / H * (1.0D0 + Rkfe3 / H * (1.0D0 + Rkfe4 / H))))
   afe1 = Rkfe1 / H * afe0
   afe2 = Rkfe2 / H * afe1
   afe3 = Rkfe3 / H * afe2
   afe4 = Rkfe4 / H * afe3

   altx(1) = Total
   fetx(1) = Totfe
   Loop_1_1: DO

      DO i = 1, 2
         frtio1 = 0.0
         frtio2 = 0.0
         srtio1 = 0.0
         srtio2 = 0.0
         alt1 = altx(i)
         fet1 = fetx(i)

         !       compute sulfate complexation
         IF (St > 0.0D0) THEN
            a = Rkals2 * alt1 * aal0 + Rkfes2 * fet1 * afe0
            b = 1.0D0 + Rkals1 * alt1 * aal0 + Rkfes1 * fet1 * afe0
            c = -St
            S1 = (-b + dsqrt(b * b - 4.0D0 * a * c)) / (2.0D0 * a)
            srtio1 = aal0 * (Rkals1 * S1 + Rkals2 * S1 * S1)
            srtio2 = afe0 * (Rkfes1 * S1 + Rkfes2 * S1 * S1)
         END IF

         !       compute fluoride complexation
         IF (Ft > 0.0D0) THEN
            a = -Ft
            b = 1.0D0 + Rkalf1 * alt1 * aal0 + Rkfef1 * fet1 * afe0
            c = Rkalf2 * alt1 * aal0 + Rkfef2 * fet1 * afe0
            d = Rkalf3 * alt1 * aal0 + Rkfef3 * fet1 * afe0
            e = Rkalf4 * alt1 * aal0
            f = Rkalf5 * alt1 * aal0
            g = Rkalf6 * alt1 * aal0
            nxx = 6
            F1 = newton(nxx, Ft, a, b, c, d, e, f, g)
            frtio1 = aal0 &
                  * (Rkalf1 * F1 + Rkalf2 * F1**2.0D0 + Rkalf3 * F1**3.0D0 + Rkalf4 * F1**4.0D0 + &
                  & Rkalf5 * F1**5.0D0 + Rkalf6 * F1**6.0D0)
            frtio2 = afe0 * (Rkfef1 * F1 + Rkfef2 * F1**2.0D0 + Rkfef3 * F1**3.0D0)
         END IF

         altx(i + 1) = Total / (1.0 + frtio1 + srtio1)
         fetx(i + 1) = Totfe / (1.0 + frtio2 + srtio2)

         IF (dabs((altx(i + 1) - altx(i)) / altx(i)) < 0.001) THEN
            IF (Totfe <= 0.0) EXIT Loop_1_1
            IF (dabs((fetx(i + 1) - fetx(i)) / fetx(i)) < 0.001) EXIT Loop_1_1
         END IF

      END DO

      slope1 = (altx(3) - altx(2)) / (altx(2) - altx(1))

      IF (Totfe > 0.0) slope2 = (fetx(3) - fetx(2)) / (fetx(2) - fetx(1))

      altx(1) = altx(3) + slope1 / (1.0 - slope1) * (altx(3) - altx(2))

      IF (Totfe > 0.0) fetx(1) = fetx(3) + slope2 / (1.0 - slope2) * (fetx(3) - fetx(2))
   END DO Loop_1_1

   !     H2c03(*) __ hco3(-) __ co3(-2)

   ac0 = 1.0D0 / (1.0D0 + Rkc1 / H * (1.0D0 + Rkc2 / H))
   ac1 = Rkc1 / H * ac0
   ac2 = Rkc2 / H * ac1
   Tic = Co2 * (273.15 / Twkelv) * Rkhco2 / ac0

   !     compute components of alkalinity CO3--AL--H2O

   Alkc = (ac1 + 2.0D0 * ac2) * Tic
   Alkal = (4.0D0 * aal4 + 3.0D0 * aal3 + 2.0D0 * aal2 + aal1) * alt1
   Alkfe = (4.0D0 * afe4 + 3.0D0 * afe3 + 2.0D0 * afe2 + afe1) * fet1
   Alkw = Rkw / H - H
   alkt = Alkc + Alkal + Alkw + Alkfe

   error = alkt - Alk
   IF (dabs(error) < 1.0D-8) THEN

      Ph = -dlog10(H)
      Fefree = fet1 * afe0
      Feoh = fet1 - Fefree
      Fef = fet1 * frtio2
      Fes = fet1 * srtio2
      Alfree = alt1 * aal0
      Aloh = alt1 - Alfree
      Alf = alt1 * frtio1
      Als = alt1 * srtio1
   ELSE
      IF (min * max/=1) THEN
         IF (error < 0.0) THEN
            !         under-estimate, set upper limit, set max = 1
            hmax = H
            ermax = error
            max = 1
            IF (min == 1) GOTO 150
            H = H * 0.5
         ELSE
            !         over-estimate, set lower limit, set min = 1
            hmin = H
            ermin = error
            min = 1
            IF (max == 1) GOTO 150
            H = H * 2.0
         END IF
         GOTO 100
      END IF

      150 iter = iter + 1

      IF (iter <= 1) THEN
         slope = (ermax - ermin) / (hmax - hmin)
         H = hmax - ermax / slope
      ELSE
         CALL conv(hmin, hmax, ermin, ermax, error, H)
      END IF

      GOTO 100
   END IF

END SUBROUTINE accal3


SUBROUTINE accal4(Total, Totfe, Totmn, Totac, Cond, Rmlwal, Rmlwfe, Rmlwmn, Rcoefm, Rcoefh, H, Ph, &
      & Newal, Newfe, Newmn, Newac)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     estimates pH value based on total Al, final ferric iron conc.
   !  (Fe 3+), Manganese (Mn 2+)

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Total
   REAL(KIND=REAL64), INTENT(IN) :: Totfe
   REAL(KIND=REAL64), INTENT(IN) :: Totmn
   REAL(KIND=REAL64), INTENT(IN) :: Totac
   REAL(KIND=REAL64), INTENT(IN) :: Cond
   REAL(KIND=REAL64), INTENT(IN) :: Rmlwal
   REAL(KIND=REAL64), INTENT(IN) :: Rmlwfe
   REAL(KIND=REAL64), INTENT(IN) :: Rmlwmn
   REAL(KIND=REAL64), INTENT(IN) :: Rcoefm
   REAL(KIND=REAL64), INTENT(IN) :: Rcoefh
   REAL(KIND=REAL64), INTENT(INOUT) :: H
   REAL(KIND=REAL64), INTENT(OUT) :: Ph
   REAL(KIND=REAL64), INTENT(OUT) :: Newal
   REAL(KIND=REAL64), INTENT(OUT) :: Newfe
   REAL(KIND=REAL64), INTENT(OUT) :: Newmn
   REAL(KIND=REAL64), INTENT(OUT) :: Newac

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TOTAL  - initial total aluminum concentration     mol/L
   !     TOTFE  - initial total iron concentration         mol/L
   !     TOTMN  - initial total manganese concentration    mol/L
   !     TOTAC  - initial acidity                          mol/L
   !     COND   - conductivity    (microSiemens/cm)        uS/cm
   !     RMLWAL - mole weight aluminum
   !     RMLWFE - mole weight of iron
   !     RMLWMN - mole weight of manganese
   !     RCOEFM - coefficient for metal precipitation (user-defined)
   !     RCOEFH - coefficient for pH (user-defined)
   !     H      - hydrogen concentration                   mol/L
   !     PH     - new pH
   !     NEWAL  - new concentration of aluminum            mol/L
   !     NEWFE  - new concentration of iron                mol/L
   !     NEWMN  - new concentration of manganese           mol/L
   !     NEWAC  - new calculated acidity                   mol/L

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ivalal, ivalfe, ivalmn
   REAL(KIND=REAL64) :: rac, racth, ractoh, ral, rcac, rcal, rcfe, rcmn, rfacta, rfactb, rfactc, &
         & rfactd, rfe, rgamma, rhpow, rih, rion, riph, rk, rkpow, rksp1, rksp2, rmn, &
         & rpartps, rstdpot, tmpal, tmpalr, tmpfe, tmpfer, tmpmc, tmpmn, tmpmnr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize constants used in pH determining algorithm
   ivalfe = 3
   ivalal = 3
   ivalmn = 2
   rfacta = 0.5029
   rfactd = 10.0**(-3.0)
   rfactb = 0.014 * rfactd
   rfactc = 0.24
   rstdpot = -0.615
   rpartps = 0.21
   rksp1 = 10**(-33.00)
   rksp2 = 10**(-38.46)

   !     set initial estimate of [H+]
   IF (H < 10.0D-2) THEN
      !       use previous value
      rih = H
   ELSE
      !       use ph=6.5
      rih = 10.0**(-6.5)
   END IF

   !     calculate initial pH
   riph = -dlog10(H)

   !     compute free aluminum conc.

   rion = Cond * rfactb

   rkpow = -rfacta * (ivalal**2.0D0) * ((dsqrt(rion) / (1.0D0 + dsqrt(rion))) - rfactc * rion)
   rgamma = 10.0D0**(rkpow)
   racth = H
   ractoh = 10.0D0**(-14) / racth

   ral = (rksp1 / (rgamma * ractoh**3.0D0)) * Total

   IF (rih < 10.0D-7) THEN
      tmpal = Total * (1.0D0 - Rcoefm)
      rcal = tmpal
   ELSE
      tmpalr = Total * rgamma
      IF (tmpalr >= ral) THEN
         tmpal = ral
         rcal = Total - tmpalr
      ELSE
         rcal = 0.0
      END IF
   END IF
   Newal = Total - rcal

   !     compute ferric iron concentration

   rkpow = -rfacta * (ivalfe**2.0D0) * ((dsqrt(rion) / (1.0D0 + dsqrt(rion))) - rfactc * rion)
   rgamma = 10.0D0**(rkpow)
   racth = H
   ractoh = 10.0D0**(-14) / racth

   rfe = (rksp2 / (rgamma * ractoh**3.0D0)) * Totfe

   IF (rih < 10.0D-7) THEN
      tmpfe = Totfe * (1.0D0 - Rcoefm)
      rcfe = tmpfe
   ELSE
      tmpfer = Totfe * rgamma
      IF (Totfe >= rfe) THEN
         tmpfe = rfe
         rcfe = Totfe - tmpfer
      ELSE
         rcfe = 0.0
      END IF
   END IF
   Newfe = Totfe - rcfe

   !     compute manganese concentration

   rkpow = -rfacta * (ivalmn**2.0D0) * ((dsqrt(rion) / (1.0D0 + dsqrt(rion))) - rfactc * rion)
   rgamma = 10.0D0**(rkpow)
   racth = H
   rk = 10.0D0**(2.0D0 * rstdpot / rfacta)
   rmn = (rk * (racth**2.0D0)) / (rgamma * (rpartps**(0.5)))

   IF (rih < 10.0D-7) THEN
      tmpmn = Totmn * (1.0D0 - Rcoefm)
      rcmn = tmpmn
   ELSE
      tmpmnr = Totmn * rgamma
      IF (Totmn >= rmn) THEN
         tmpmn = rmn
         rcmn = Totmn - tmpmnr
      ELSE
         rcmn = 0.0
      END IF
   END IF
   Newmn = Totmn - rcmn

   !     recalculate pH

   rhpow = dlog10(rih)
   racth = 10.0D0**rhpow
   rkpow = -rfacta * ((dsqrt(rion) / (1.0D0 + dsqrt(rion))) - rfactc * rion)
   !     use the change in conc. values
   rgamma = 10.0D0**(rkpow)
   tmpmc = ((3.0D0 * rcfe) + (3.0D0 * rcal) + (2.0D0 * rcmn)) * rgamma * (1.0D0 - ( &
         (riph + Rcoefh) / 10.0D0))
   !     new pH
   Ph = -dlog10(racth + tmpmc)

   !     new H value
   H = 10.0**(-Ph)

   !     compute acidity

   !     use the initial conc. of the metals
   rac = (3.0D0 * Totfe) + (3.0D0 * Total) + (2.0D0 * Totmn) + 10.0D0**(-riph)

   !     use the change in conc. of the metals
   rcac = (3.0D0 * rcfe) + (3.0D0 * rcal) + (2.0D0 * rcmn) + 10.0D0**(-Ph)

   IF (Ph > 7.0D0) THEN
      Newac = 0.0D0
   ELSE IF (Ph < 2.0D0) THEN
      !         use the new acidity calculated from the recalculated conc. of metals
      Newac = rcac
   ELSE
      Newac = (rcac * Totac) / rac
   END IF

END SUBROUTINE accal4


SUBROUTINE acdata(Twkelv, Optflg, Kspflg, Fraco2, Rkspin, Rksp, Co2, Rkhco2, Rkh2o, Rkco21, &
      & Rkco22, Rkal1, Rkal2, Rkal3, Rkal4, Rkals1, Rkals2, Rkalf1, Rkalf2, Rkalf3, &
      & Rkalf4, Rkalf5, Rkalf6, Rkfe1, Rkfe2, Rkfe3, Rkfe4, Rkfes1, Rkfes2, Rkfef1, &
      & Rkfef2, Rkfef3)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Initialize constants and assign temperature-dependent values to
   !     constants used by acidph routines

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Twkelv
   INTEGER, INTENT(IN) :: Optflg
   INTEGER, INTENT(IN) :: Kspflg
   REAL(KIND=REAL64), INTENT(OUT) :: Fraco2
   REAL(KIND=REAL64), INTENT(OUT) :: Rkspin
   REAL(KIND=REAL64), INTENT(OUT) :: Rksp
   REAL(KIND=REAL64), INTENT(OUT) :: Co2
   REAL(KIND=REAL64), INTENT(OUT) :: Rkhco2
   REAL(KIND=REAL64), INTENT(OUT) :: Rkh2o
   REAL(KIND=REAL64), INTENT(OUT) :: Rkco21
   REAL(KIND=REAL64), INTENT(OUT) :: Rkco22
   REAL(KIND=REAL64), INTENT(OUT) :: Rkal1
   REAL(KIND=REAL64), INTENT(OUT) :: Rkal2
   REAL(KIND=REAL64), INTENT(OUT) :: Rkal3
   REAL(KIND=REAL64), INTENT(OUT) :: Rkal4
   REAL(KIND=REAL64), INTENT(OUT) :: Rkals1
   REAL(KIND=REAL64), INTENT(OUT) :: Rkals2
   REAL(KIND=REAL64), INTENT(OUT) :: Rkalf1
   REAL(KIND=REAL64), INTENT(OUT) :: Rkalf2
   REAL(KIND=REAL64), INTENT(OUT) :: Rkalf3
   REAL(KIND=REAL64), INTENT(OUT) :: Rkalf4
   REAL(KIND=REAL64), INTENT(OUT) :: Rkalf5
   REAL(KIND=REAL64), INTENT(OUT) :: Rkalf6
   REAL(KIND=REAL64), INTENT(OUT) :: Rkfe1
   REAL(KIND=REAL64), INTENT(OUT) :: Rkfe2
   REAL(KIND=REAL64), INTENT(OUT) :: Rkfe3
   REAL(KIND=REAL64), INTENT(OUT) :: Rkfe4
   REAL(KIND=REAL64), INTENT(OUT) :: Rkfes1
   REAL(KIND=REAL64), INTENT(OUT) :: Rkfes2
   REAL(KIND=REAL64), INTENT(OUT) :: Rkfef1
   REAL(KIND=REAL64), INTENT(OUT) :: Rkfef2
   REAL(KIND=REAL64), INTENT(OUT) :: Rkfef3

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TWKELV - ???
   !     OPTFLG - ???
   !     KSPFLG - ???
   !     FRACO2 - ???
   !     RKSPIN - ???
   !     RKSP   - ???
   !     CO2    - ???
   !     RKHCO2 - ???
   !     RKH2O  - ???
   !     RKCO21 - ???
   !     RKCO22 - ???
   !     RKAL1  - ???
   !     RKAL2  - ???
   !     RKAL3  - ???
   !     RKAL4  - ???
   !     RKALS1 - ???
   !     RKALS2 - ???
   !     RKALF1 - ???
   !     RKALF2 - ???
   !     RKALF3 - ???
   !     RKALF4 - ???
   !     RKALF5 - ???
   !     RKALF6 - ???
   !     RKFE1  - ???
   !     RKFE2  - ???
   !     RKFE3  - ???
   !     RKFE4  - ???
   !     RKFES1 - ???
   !     RKFES2 - ???
   !     RKFEF1 - ???
   !     RKFEF2 - ???
   !     RKFEF3 - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: atmco2, ta

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Al - OH and Al - SO4 complexation constants
   Rkal1 = 1.03D-5
   Rkal2 = 7.14D-6
   Rkal3 = 1.0D-14
   Rkal4 = 94.2
   Rkals1 = 1.63D3
   Rkals2 = 1.29D5

   !     Al - F complexation constants
   Rkalf1 = 1.05D7
   Rkalf2 = 5.77D12
   Rkalf3 = 1.07D17
   Rkalf4 = 5.37D19
   Rkalf5 = 8.33D20
   Rkalf6 = 7.49D20

   !     Fe - F complexation constants
   Rkfef1 = 1.0D6
   Rkfef2 = 1.585D9
   Rkfef3 = 5.012D11

   !     Fe - OH and Fe - SO4 complexation constants
   Rkfe1 = 6.457D-3
   Rkfe2 = 3.162D-4
   Rkfe3 = 3.981D-8
   Rkfe4 = 3.162D-9
   Rkfes1 = 1.413D4
   Rkfes2 = 2.399D5

   !     atmospheric CO2 (atm)
   atmco2 = 3.16D-4

   !     first dissociation constant of H2CO3
   Rkco21 = 10.0**(545.56 + 0.12675 * Twkelv - 215.21 * dlog10(Twkelv) - 17052.0 / Twkelv)

   !     second dissociation constant of H2CO3
   Rkco22 = 10.0**(-2902.39 / Twkelv - 0.02379 * Twkelv + 6.498)

   !     ion product of water (Stumm and Morgan, 1981, p. 127)
   Rkh2o = 10.0**(-4470.99 / Twkelv + 6.0875 - 0.01706 * Twkelv)

   !     -log(henry's law constant of co2) in units of mole/liter/atm
   ta = -2385.73 / Twkelv + 14.0184 - 0.0152642 * Twkelv

   !     use ideal gas law to convert to dimensionless form
   Rkhco2 = 10.0**(-ta) * 0.082057 * Twkelv

   !     compute CO2 concentration as fraction of atmospheric value
   Co2 = Fraco2 * atmco2 * 10.0**(-ta)

   !     ksp of solid mineral
   IF (Optflg == 1) THEN
      !       gibbsite
      IF (Kspflg == 2) THEN
         !         microcrystalline (flag=2)
         Rksp = 2.308D-33
      ELSE IF (Kspflg == 3) THEN
         !         natural (flag=3)
         Rksp = 6.068D-34
      ELSE IF (Kspflg == 4) THEN
         !         synthetic (flag=4)
         Rksp = 1.329D-34
      ELSE IF (Kspflg == 5) THEN
         !         user value (flag=5)
         Rksp = Rkspin
      ELSE
         !         amorphous (flag=1 or flag=invalid)
         Rksp = 6.501D-32
      END IF
      Rksp = Rksp * dexp(32.0632 - 9560.0 / Twkelv)

   ELSE IF (Optflg == 2) THEN
      !       fe(oh)3
      Rksp = 2.7

      !       ksp not used
   END IF

END SUBROUTINE acdata


SUBROUTINE aciacc(Frmrow, Torow)
   USE hspf_scratch_crhac, ONLY: &
         acflx1, &
         acflx2, &
         acflx3, &
         acflxc, &
         acflxg, &
         acinfl, &
         nexits, &
         numchm
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes in module section ACIDPH for printout

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - source row of flux array being accumulated
   !     TOROW  - target row of flux array being accumulated

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i10, i7

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL accvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i7 = 7
   i10 = 10

   !     inflows
   CALL accvec(i7, ACinfl(1, Frmrow), ACinfl(1, Torow))

   !     outflows
   CALL accvec(i7, ACflx1(1, Frmrow), ACflx1(1, Torow))

   !     individual exit outflows
   IF (NExits > 1) THEN
      DO i = 1, NUmchm
         CALL accvec(NExits, ACflx2(1, i, Frmrow), ACflx2(1, i, Torow))
      END DO
   END IF

   !     computed fluxes
   CALL accvec(i7, ACflx3(1, Frmrow), ACflx3(1, Torow))

   !     section CONS fluxes
   CALL accvec(i10, ACflxc(1, Frmrow), ACflxc(1, Torow))

   !     section GQUAL fluxes
   CALL accvec(i7, ACflxg(1, Frmrow), ACflxg(1, Torow))

END SUBROUTINE aciacc


SUBROUTINE acidrb
   USE hspf_scratch_crhac, ONLY: &
         acconv, &
         acf1fp, &
         acf2fp, &
         acfcfp, &
         acfgfp, &
         acflx1, &
         acflx2, &
         acflxc, &
         acflxg, &
         acinfl, &
         ivl1, &
         nexits, &
         numchm, &
         numcon, &
         numgql, &
         rcacix
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Section ACIDPH
   !     put current values of all mean-valued output time series in pad

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, NUmchm
      !       outflows
      IF (ACf1fp(i) >= 1) PAd(ACf1fp(i) + IVl1) = ACflx1(i, 1) * ACconv(i)
      !       inflows
      IF (RCacix(i) >= 1) PAd(RCacix(i) + IVl1) = ACinfl(i, 1) * ACconv(i)
   END DO

   !     individual exit outflows
   IF (NExits > 1) THEN
      DO j = 1, NUmchm
         DO i = 1, NExits
            IF (ACf2fp(i, j) >= 1) PAd(ACf2fp(i, j) + IVl1) = ACflx2(i, j, 1) * ACconv(i)
         END DO
      END DO
   END IF

   !     section cons fluxes
   DO i = 1, NUmcon
      IF (ACfcfp(i) >= 1) PAd(ACfcfp(i) + IVl1) = ACflxc(i, 1)
   END DO

   !     section gqual fluxes
   DO i = 1, NUmgql
      IF (ACfgfp(i) >= 1) PAd(ACfgfp(i) + IVl1) = ACflxg(i, 1)
   END DO

END SUBROUTINE acidrb


SUBROUTINE acidrp
   USE hspf_scratch_crhac, ONLY: &
         accnfp, &
         acconc, &
         acconv, &
         acph, &
         acphfp, &
         acstfp, &
         acstor, &
         ivl1, &
         numchm
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Section ACIDPH
   !     put current values of all point-valued output time series in pad

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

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

   !     state variables (concentrations and storages)
   DO i = 1, NUmchm
      IF (ACcnfp(i) >= 1) PAd(ACcnfp(i) + IVl1) = ACconc(i)
      IF (ACstfp(i) >= 1) PAd(ACstfp(i) + IVl1) = ACstor(i, 1) * ACconv(i)
   END DO

   !     ph value
   IF (ACphfp >= 1) PAd(ACphfp + IVl1) = ACph

END SUBROUTINE acidrp


SUBROUTINE aciprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_crhac, ONLY: &
         acconc, &
         acconv, &
         acflag, &
         acflx1, &
         acflx2, &
         acflx3, &
         acinfl, &
         acname, &
         acph, &
         acstor, &
         acwcnt, &
         bflag, &
         datim, &
         messu, &
         msgfl, &
         nexits, &
         numchm, &
         pflag, &
         rchno, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units, calculate
   !     materials balance, and print results

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(IN) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UNITFG - printout units flag, 1=english, 2=metric
   !     LEV    - level of printout, 2=pivl, 3=day, 4=month, 5=year
   !     PRINTU - unit number for printout
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i2, ix, j, jlen
   REAL, DIMENSION(1 + NUmchm * (9 + NExits * 2)) :: aprint
   CHARACTER(256), DIMENSION(1 + NUmchm * (9 + NExits * 2)) :: chead
   REAL :: chmdif, chmin, facta, factac, factb, factc
   INTEGER, DIMENSION(1 + NUmchm * (9 + NExits * 2)) :: clen
   CHARACTER(8), DIMENSION(2) :: concu
   CHARACTER(1), DIMENSION(2) :: cstr
   INTEGER, DIMENSION(5) :: exdat
   CHARACTER(4) :: massu, massum
   REAL, DIMENSION(7) :: prcf1, prcf3, prif, prst2, prst2s
   REAL, DIMENSION(5, 7) :: prcf2
   CHARACTER(12), DIMENSION(NUmchm) :: stavar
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

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   DO i = 1, NUmchm
      WRITE(stavar(i), 99003)(ACname(i, j), j = 1, 3)
      99003 FORMAT(3A4)
   END DO

   concu(1) = "(MOLE/L)"
   concu(2) = "  (MG/L)"
   massum = "MOLE"

   DO i = 1, 5
      DO j = 1, 7
         prcf2(i, j) = 0.0
      END DO
   END DO

   !     assign values to conversion factors
   IF (Unitfg == 1) THEN
      !       printout is in english system
      massu = "  LB"
      IF (UUnits == 1) THEN
         !         english to english
         facta = 6.23E-2
         factb = 0.0
         factc = 28.3
      ELSE
         !         metric to english
         facta = 2.2
         factb = 0.0
         factc = 1.0E3
      END IF
   ELSE
      !       printout is in metric system
      massu = "  KG"
      IF (UUnits == 1) THEN
         !         english to metric
         facta = 2.83E-2
         factb = 0.0
         factc = 28.3
      ELSE
         !         metric to metric
         facta = 1.0
         factb = 0.0
         factc = 1.0E3
      END IF
   END IF

   !     convert to external units
   DO i = 1, NUmchm

      !       storages
      prst2(i) = ACstor(i, 1) * facta * ACconv(i)
      prst2s(i) = ACstor(i, Lev) * facta * ACconv(i)

      !       inflows
      prif(i) = ACinfl(i, Lev) * facta * ACconv(i)

      !       outflows
      prcf1(i) = ACflx1(i, Lev) * facta * ACconv(i)

      !       exit outflows
      IF (NExits > 1) THEN
         factac = facta * ACconv(i)
         CALL trnvec(NExits, ACflx2(1, i, Lev), factac, factb, prcf2(1, i))
      END IF

      !       computed fluxes
      prcf3(i) = ACflx3(i, Lev) * facta * ACconv(i)

   END DO

   !     print results

   IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", "*** ACIDPH ***")

      !       state variable names
      WRITE(Printu, 99002)((ACname(i, j), j = 1, 3), i = 1, NUmchm)
      99002 FORMAT(/, " ", "  STATE VARIABLES", 13X, 7(2X, 3A4), /)

      !       concentrations

      !       molar conc units
      IF (ACflag(1) == 1 .OR. ACflag(1) == 3) WRITE(Printu, 99004) concu(1), &
            & (ACconc(i), i = 1, NUmchm)

      !       mass conc units (mg/l)
      IF (ACflag(1) == 2 .OR. ACflag(1) == 3) WRITE(Printu, 99004) concu(2), &
            & (ACconv(i) * ACconc(i) * 1000.0, i = 1, NUmchm)

      !       storages

      !       molar units
      IF (ACflag(1) == 1 .OR. ACflag(1) == 3) WRITE(Printu, 99005) massum, &
            & ((ACstor(i, 1) * factc), i = 1, NUmchm)

      !       mass units
      IF (ACflag(1) == 2 .OR. ACflag(1) == 3) WRITE(Printu, 99005) massu, (prst2(i), i = 1, NUmchm)

      !       ph value
      WRITE(Printu, 99006) ACph
      99006 FORMAT(/, " ", "    pH VALUE", 22X, f10.2)

      !       fluxes
      WRITE(Printu, 99007)
      99007 FORMAT(/, " ", "  FLUXES", /)

      !       inflows

      !       molar units
      IF (ACflag(1) == 1 .OR. ACflag(1) == 3) WRITE(Printu, 99008) massum, &
            & ((ACinfl(i, Lev) * factc), i = 1, NUmchm)

      !       mass units
      IF (ACflag(1) == 2 .OR. ACflag(1) == 3) WRITE(Printu, 99008) massu, (prif(i), i = 1, NUmchm)

      !       outflows

      !       molar units
      IF (ACflag(1) == 1 .OR. ACflag(1) == 3) WRITE(Printu, 99009) massum, &
            & ((ACflx1(i, Lev) * factc), i = 1, NUmchm)

      !       mass units
      IF (ACflag(1) == 2 .OR. ACflag(1) == 3) WRITE(Printu, 99009) massu, (prcf1(i), i = 1, NUmchm)

      !       exit outflows
      IF (NExits > 1) THEN

         !         molar units
         IF (ACflag(1) == 1 .OR. ACflag(1) == 3) THEN
            WRITE(Printu, 99010) massum
            DO i = 1, NExits
               WRITE(Printu, 99011) i, ((ACflx2(i, j, Lev) * factc), j = 1, NUmchm)
            END DO
         END IF

         !         mass units
         IF (ACflag(1) == 2 .OR. ACflag(1) == 3) THEN
            WRITE(Printu, 99010) massu
            DO i = 1, NExits
               WRITE(Printu, 99011) i, (prcf2(i, j), j = 1, NUmchm)
            END DO
         END IF
      END IF

      !       material balance check
      WRITE(unitid, 99012) massu
      99012 FORMAT("    ", a4)
   END IF

   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      IF (ACflag(1) == 1 .OR. ACflag(1) == 3) THEN
         DO i = 1, NUmchm
            acnt = acnt + 1
            aprint(acnt) = ACconc(i)
            chead(acnt) = trim(stavar(i)) // "-CONC-"
            chead(acnt) = trim(chead(acnt)) // concu(1)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      IF (ACflag(1) == 2 .OR. ACflag(1) == 3) THEN
         DO i = 1, NUmchm
            acnt = acnt + 1
            aprint(acnt) = ACconv(i) * ACconc(i) * 1000.0
            chead(acnt) = trim(stavar(i)) // "-CONC-"
            chead(acnt) = trim(chead(acnt)) // concu(2)
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      IF (ACflag(1) == 1 .OR. ACflag(1) == 3) THEN
         DO i = 1, NUmchm
            acnt = acnt + 1
            aprint(acnt) = ACstor(i, 1) * factc
            chead(acnt) = trim(stavar(i)) // "-CONC-"
            chead(acnt) = trim(chead(acnt)) // massum
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      IF (ACflag(1) == 2 .OR. ACflag(1) == 3) THEN
         DO i = 1, NUmchm
            acnt = acnt + 1
            aprint(acnt) = prst2(i)
            chead(acnt) = trim(stavar(i)) // "-CONC-"
            chead(acnt) = trim(chead(acnt)) // massu
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      acnt = acnt + 1
      aprint(acnt) = ACph
      chead(acnt) = "pH"
      clen(acnt) = len_trim(chead(acnt))
      IF (ACflag(1) == 1 .OR. ACflag(1) == 3) THEN
         DO i = 1, NUmchm
            acnt = acnt + 1
            aprint(acnt) = ACinfl(i, Lev) * factc
            chead(acnt) = trim(stavar(i)) // "-CONC-"
            chead(acnt) = trim(chead(acnt)) // massum
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      IF (ACflag(1) == 2 .OR. ACflag(1) == 3) THEN
         DO i = 1, NUmchm
            acnt = acnt + 1
            aprint(acnt) = prif(i)
            chead(acnt) = trim(stavar(i)) // "-CONC-"
            chead(acnt) = trim(chead(acnt)) // massu
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      IF (ACflag(1) == 1 .OR. ACflag(1) == 3) THEN
         DO i = 1, NUmchm
            acnt = acnt + 1
            aprint(acnt) = ACflx1(i, Lev) * factc
            chead(acnt) = trim(stavar(i)) // "-CONC-"
            chead(acnt) = trim(chead(acnt)) // massum
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      IF (ACflag(1) == 2 .OR. ACflag(1) == 3) THEN
         DO i = 1, NUmchm
            acnt = acnt + 1
            aprint(acnt) = prcf1(i)
            chead(acnt) = trim(stavar(i)) // "-CONC-"
            chead(acnt) = trim(chead(acnt)) // massu
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      IF (NExits > 1) THEN
         IF (ACflag(1) == 1 .OR. ACflag(1) == 3) THEN
            DO i = 1, NExits
               CALL intchr(i, i2, i1, jlen, cstr)
               DO j = 1, NUmchm
                  acnt = acnt + 1
                  aprint(acnt) = ACflx2(i, j, Lev) * factc
                  chead(acnt) = trim(stavar(j)) // "-OUTFLOW-EXIT-"
                  DO ix = 1, jlen
                     chead(acnt) = trim(chead(acnt)) // cstr(ix)
                  END DO
                  chead(acnt) = trim(chead(acnt)) // "-"
                  chead(acnt) = trim(chead(acnt)) // massum
                  clen(acnt) = len_trim(chead(acnt))
               END DO
            END DO
         END IF
         IF (ACflag(1) == 2 .OR. ACflag(1) == 3) THEN
            DO i = 1, NExits
               CALL intchr(i, i2, i1, jlen, cstr)
               DO j = 1, NUmchm
                  acnt = acnt + 1
                  aprint(acnt) = prcf2(i, j)
                  chead(acnt) = trim(stavar(j)) // "-OUTFLOW-EXIT-"
                  DO ix = 1, jlen
                     chead(acnt) = trim(chead(acnt)) // cstr(ix)
                  END DO
                  chead(acnt) = trim(chead(acnt)) // "-"
                  chead(acnt) = trim(chead(acnt)) // massu
                  clen(acnt) = len_trim(chead(acnt))
               END DO
            END DO
         END IF
      END IF
   END IF

   DO i = 1, NUmchm
      chmin = prif(i)
      chmdif = chmin - prcf1(i)
      chmdif = chmdif + prcf3(i)
      IF (prcf3(i) > 0.0) chmin = chmin + prcf3(i)

      j = 3
      CALL balchk(j, RChno, DAtim, MEssu, Printu, MSgfl, prst2s(i), prst2(i), chmin, chmdif, &
            & unitid, i, ACwcnt(1))
   END DO

   IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(11) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'RCHRES  ',RCHNO,'ADCALC  ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "RCHRES  ", RChno, "ADCALC  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(11) = -BFlag(11)
      END IF
      !       WRITE (BINU) I1,'RCHRES  ',RCHNO,'ADCALC  ',UNITFG,
      !    1               LEV,(EXDAT(J),J=1,5),(APRINT(J),J=1,ACNT)
      CALL binrec(Binu, "RCHRES  ", RChno, "ADCALC  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99004 FORMAT(" ", "    CONCENTRATION  ", a8, 3X, 7(4X, 1PE10.3))
   99005 FORMAT(" ", "    STORAGE  (", a4, ")", 11X, 7(4X, 1PE10.3))
   99008 FORMAT(" ", "    INFLOW   (", a4, ")", 11X, 7(4X, 1PE10.3))
   99009 FORMAT(" ", "    OUTFLOW  (", a4, ")", 11X, 7(4X, 1PE10.3))
   99010 FORMAT(" ", "    INDIVIDUAL EXIT OUTFLOWS  (", a4, ")")
   99011 FORMAT(" ", 6X, "EXIT", i2, 18X, 7(4X, 1PE10.3))

END SUBROUTINE aciprt


SUBROUTINE acirst(Lev)
   USE hspf_scratch_crhac, ONLY: &
         acflx1, &
         acflx2, &
         acflx3, &
         acflxc, &
         acflxg, &
         acinfl, &
         acstor, &
         nexits, &
         numchm
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     reset state variables and fluxes for module section ACIDPH

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - level of array being reset

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i10, i7
   REAL :: rzero

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i7 = 7
   i10 = 10

   rzero = 0.0

   !     inflows
   CALL setvec(i7, rzero, ACinfl(1, Lev))

   !     outflows
   CALL setvec(i7, rzero, ACflx1(1, Lev))

   !     individual exit outflows
   IF (NExits > 1) THEN
      DO i = 1, NUmchm
         CALL setvec(NExits, rzero, ACflx2(1, i, Lev))
      END DO
   END IF

   !     storages
   DO i = 1, NUmchm
      ACstor(i, Lev) = ACstor(i, 1)
   END DO

   !     computed fluxes
   CALL setvec(i7, rzero, ACflx3(1, Lev))

   !     section cons fluxes
   CALL setvec(i10, rzero, ACflxc(1, Lev))

   !     section gqual fluxes
   CALL setvec(i7, rzero, ACflxg(1, Lev))

END SUBROUTINE acirst


SUBROUTINE conv(Hmin, Hmax, Ermin, Ermax, Error, H)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convergence algorithm for acid ph module

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(INOUT) :: Hmin
   REAL(KIND=REAL64), INTENT(INOUT) :: Hmax
   REAL(KIND=REAL64), INTENT(INOUT) :: Ermin
   REAL(KIND=REAL64), INTENT(INOUT) :: Ermax
   REAL(KIND=REAL64), INTENT(IN) :: Error
   REAL(KIND=REAL64), INTENT(INOUT) :: H

   !  + + + ARGUMENT DEFINITIONS + + +
   !     HMIN   - ???
   !     HMAX   - ???
   !     ERMIN  - ???
   !     ERMAX  - ???
   !     ERROR  - ???
   !     H      - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: max, min
   REAL(KIND=REAL64) :: smax, smin, tmax, tmin, xmax, xmin

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   min = 0
   max = 0
   IF (Error < 0.0) min = 1
   IF (Error > 0.0) max = 1
   smin = (Ermin - Error) / (Hmin - H)
   smax = (Ermax - Error) / (Hmax - H)
   xmin = Hmin - Ermin / smin
   xmax = Hmax - Ermax / smax
   tmax = dabs(H - Hmin)
   tmin = dabs(H - Hmax)

   IF (min == 1) THEN
      Ermin = Error
      Hmin = H
   END IF

   IF (max == 1) THEN
      Ermax = Error
      Hmax = H
   END IF

   IF ((xmax - Hmax) * (xmax - Hmin) >= 0.0) THEN
      xmax = Hmin
      tmax = 1.0
      tmin = 2.0
   ELSE IF ((xmin - Hmax) * (xmin - Hmin) >= 0.0) THEN
      xmin = Hmax
      tmin = 1.0
      tmax = 2.0
   END IF

   H = (tmax * xmax + tmin * xmin) / (tmax + tmin)

END SUBROUTINE conv


FUNCTION newton(M, Xmax, A, B, C, D, E, F, G)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Performs Newton-Raphson solution for acid ph module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: M
   REAL(KIND=REAL64), INTENT(IN) :: Xmax
   REAL(KIND=REAL64), INTENT(IN) :: A
   REAL(KIND=REAL64), INTENT(IN) :: B
   REAL(KIND=REAL64), INTENT(IN) :: C
   REAL(KIND=REAL64), INTENT(IN) :: D
   REAL(KIND=REAL64), INTENT(IN) :: E
   REAL(KIND=REAL64), INTENT(IN) :: F
   REAL(KIND=REAL64), INTENT(IN) :: G

   !  + + + ARGUMENT DEFINITIONS + + +
   !     M      - ???
   !     XMAX   - ???
   !     A      - multiplying factor for the linear transform A*X + B
   !     B      - shift value for the linear transform
   !     C      - ???
   !     D      - ???
   !     E      - ???
   !     F      - ???
   !     G      - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i
   REAL(KIND=REAL64) :: slope, x, x0, y0
   REAL(KIND=REAL64), DIMENSION(6) :: xton

   !  + + + FUNCTIONS + + +
   REAL(KIND=REAL64) :: newton

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 6
      xton(i) = 0.0
   END DO

   x = Xmax / 2.0
   Loop_1_1: DO

      x0 = x
      xton(1) = x0

      DO i = 2, M
         xton(i) = xton(i - 1) * x0
      END DO

      y0 = A + B * xton(1) + C * xton(2) + D * xton(3) + E * xton(4) + F * xton(5) + G * xton(6)
      slope = B + 2.0 * C * xton(1) + 3.0 * D * xton(2) + 4.0 * E * xton(3) + 5.0 * F * xton(4) &
            + 6.0 * G * xton(5)
      x = x0 - y0 / slope

      IF (dabs((x - x0) / x0) <= 0.001) THEN

         newton = x
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END FUNCTION newton
