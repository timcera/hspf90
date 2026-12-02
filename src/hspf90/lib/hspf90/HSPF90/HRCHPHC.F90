SUBROUTINE pphcar
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         outlev => crinv2_outlev
   USE hspf_scratch_crhph, ONLY: &
         alkcon, &
         brco2, &
         delt60, &
         messu, &
         msgfl, &
         ncons, &
         phecnt, &
         phpm1, &
         phpm2, &
         phst, &
         rchno, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input for section phcarb of rchres application module

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHCARB1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i1, ix, iy, j, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, omsg, omsti, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 350
   i1 = 1

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING INPUT FOR SECTION PHCARB")
   END IF

   !     error counter initialization
   PHecnt(1) = 0
   PHecnt(2) = 0

   !     flags - table-type ph-parm1
   ix = 118
   iy = 2
   CALL itable(ix, i1, iy, UUnits, PHpm1)

   IF (NCons <= 0) NCons = ALkcon

   IF (ALkcon > NCons) THEN
      !       error - invalid no. for alkcon
      CALL omsti(RChno)
      CALL omsti(ALkcon)
      CALL omsti(NCons)
      sgrp = 1
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)

   END IF

   !     other parameters - table-type ph-parm2
   ix = 119
   iy = 3
   CALL rtable(ix, i1, iy, UUnits, PHpm2)

   !     convert benthal releases from  /hr to  /ivl
   DO j = 1, 2
      BRco2(j) = BRco2(j) * DElt60
   END DO

   !     initial conditions.  table-type ph-init
   ix = 120
   iy = 3
   CALL rtable(ix, i1, iy, UUnits, PHst)

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING INPUT FOR SECTION PHCARB")
   END IF

END SUBROUTINE pphcar


SUBROUTINE phcarb
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_scratch_crhph, ONLY: &
         alkcon, &
         anaer, &
         avdepe, &
         baco2, &
         balco2, &
         benco2, &
         benrfg, &
         bodco2, &
         brco2, &
         cfcinv, &
         cfpres, &
         cnfp, &
         co2, &
         con, &
         consfg, &
         datim, &
         decco2, &
         depcor, &
         dox, &
         eovol, &
         erovol, &
         icdfp, &
         ico2, &
         iicfp, &
         invco2, &
         itic, &
         ivl1, &
         korea, &
         messu, &
         msgfl, &
         nexits, &
         oco2, &
         otic, &
         ph, &
         phcnt, &
         phecnt, &
         phyco2, &
         pyco2, &
         rchno, &
         roco2, &
         rotic, &
         satco2, &
         scrfac, &
         sovol, &
         srovol, &
         tic, &
         totco2, &
         tw, &
         vol, &
         vols, &
         zoco2, &
         zooco2
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate ph, carbon dioxide, total inorganic carbon,
   !     and alkalinity

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHCARB2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: msecnm, optyp, secnam
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   REAL :: alk, coeff1, coeff2, coeff3, coeff4, deltcd, hest, hest1, hllim, hllim1, hplus, hulim, &
         & hulim1, inv, k1equ, k2equ, kcinv, kwequ, rval, s, twkelv
   INTEGER :: convfg, flgval, phdbfg, reqfg, sclu, sgrp
   REAL(KIND=REAL64) :: dco2, dtic
   CHARACTER(6) :: opfgnm, tsnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, secnam, msecnm/"RCHRES", "PHCARB", "CONS  "/

   !  + + + EXTERNALS + + +
   EXTERNAL advect, benth, hreqts, omsg, omstd, omsti, omstr, phcalc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 350
   !     get inflowing material from pad
   IF (IIcfp > 0) THEN
      ITic = PAd(IIcfp + IVl1)
   ELSE
      ITic = 0.0
   END IF

   IF (ICdfp > 0) THEN
      ICo2 = PAd(ICdfp + IVl1)
   ELSE
      ICo2 = 0.0
   END IF

   !     advect total inorganic carbon
   dtic = TIc
   CALL advect(ITic, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, dtic, ROtic, OTic)
   TIc = REAL(dtic, KIND=KIND(TIc))

   !     advect carbon dioxide
   dco2 = CO2
   CALL advect(ICo2, VOls, SRovol, VOl, ERovol, SOvol, EOvol, NExits, dco2, ROco2, OCo2)
   CO2 = REAL(dco2, KIND=KIND(CO2))

   IF (VOl > 0.0) THEN

      IF (COnsfg == 0) THEN
         !THJ          CON(ALKCON)= PAD(CNFP(ALKCON) + IVL1)
         reqfg = 3
         tsnam = "CON   "
         tssub(1) = ALkcon
         CALL hreqts(CNfp(ALkcon), IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, RChno, tsnam, tssub, &
               & secnam, msecnm, opfgnm, flgval, rval)
         COn(ALkcon) = rval
         !         con(alkcon) is available from section cons
      END IF

      alk = REAL(COn(ALkcon), KIND=KIND(alk))
      twkelv = TW + 273.16

      !       convert tic, co2, and alk to molar concentrations for
      !       duration of phcarb section
      TIc = TIc / 12000.0
      CO2 = CO2 / 12000.0
      alk = alk / 50000.0

      IF (AVdepe > 0.17) THEN

         IF (BEnrfg == 1) THEN
            !           simulate benthal release of co2
            !           convert co2 to mg/l for use by benth
            CO2 = CO2 * 12000.0
            CALL benth(DOx, ANaer, BRco2, SCrfac, DEpcor, CO2, BEnco2)
            CO2 = CO2 / 12000.0
         ELSE
            !           benthal release of co2 is not considered
            BEnco2 = 0.0
         END IF

         !         calculate molar saturation concentration for co2 (satco2);
         !         first, calculate henry's constant, s, for co2; s is defined
         !         as the molar concentration of atmospheric co2/partial
         !         pressure of co2; cfpres corrects the equation for effects
         !         of elevation differences from sea level
         s = 10.0**((2385.73 / twkelv) - 14.0184 + 0.0152642 * twkelv)
         SAtco2 = 3.16E-04 * CFpres * s

         !         calculate increase in co2 due to atmospheric invasion;
         !         the co2 invasion is based on oxygen reaeration rate for
         !         the control volume
         kcinv = CFcinv * KOrea
         IF (kcinv >= 1.0) kcinv = 0.999
         inv = kcinv * (SAtco2 - CO2)
         INvco2 = inv * 12000.0

         !         calculate net molar co2 change due to co2 invasion,
         !         zooplankton excretion and respiration, phytoplankton
         !         and benthic algae respiration, bod decay, and benthal
         !         release of co2
         BOdco2 = DEcco2
         PHyco2 = PYco2
         ZOoco2 = ZOco2
         BAlco2 = BAco2
         TOtco2 = INvco2 + ZOoco2 + PHyco2 + BAlco2 + BOdco2 + BEnco2
         deltcd = TOtco2 / 12000.0

         !         calculate change in total inorganic carbon balance due
         !         to net co2 change
         TIc = TIc + deltcd
         IF (TIc < 0.0) TIc = 0.0
      ELSE
         !         too little water to warrant simulation of quality
         !         processes; calculate values of co2 and ph state variables
         !         based on only longitudinal advection
         INvco2 = 0.0
         ZOoco2 = 0.0
         PHyco2 = 0.0
         BAlco2 = 0.0
         BOdco2 = 0.0
         BEnco2 = 0.0
         TOtco2 = INvco2 + ZOoco2 + PHyco2 + BAlco2 + BOdco2 + BEnco2
      END IF

      !       calculate ionization product of water
      kwequ = 10.0**(-4470.99 / twkelv + 6.0875 - 0.01706 * twkelv)

      !       calculate first dissociation constant of carbonic acid
      k1equ = 10.0**(-3404.71 / twkelv + 14.8435 - 0.032786 * twkelv)

      !       calculate second dissociation constant of carbonic acid
      k2equ = 10.0**(-2902.39 / twkelv + 6.4980 - 0.02379 * twkelv)

      !       assign values to variables and coefficients used in the
      !       solution algorithm

      !       set ph to 7.0 if it is undefined (due to no water in reach)
      IF (PH < 0.0) PH = 7.0

      hest = 10.0**(-PH)
      hllim = 0.0
      hulim = 1.0
      coeff1 = alk + k1equ
      coeff2 = -kwequ + alk * k1equ + k1equ * k2equ - TIc * k1equ
      coeff3 = -2.0 * k1equ * k2equ * TIc - k1equ * kwequ + alk * k1equ * k2equ
      coeff4 = -k1equ * k2equ * kwequ

      !       store initial values for hest, hllim, and hulim; these
      !       values will be used again if the solution technique for ph
      !       does not produce a satisfactory solution within the allowed
      !       number of iterations (phcnt)
      hest1 = hest
      hllim1 = hllim
      hulim1 = hulim

      !       set printing option for internal variables in the
      !       ph solution 0
      phdbfg = 0

      !       calculate ph
      CALL phcalc(phdbfg, PHcnt, coeff1, coeff2, coeff3, coeff4, MEssu, hest, hllim, hulim, PH, &
            & convfg, hplus)

      IF (convfg == 0) THEN
         !         a satisfactory solution for ph has not been reached;
         !         write error message; repeat solution technique to print
         !         out values for internal variables
         CALL omstd(DAtim)
         CALL omsti(RChno)
         CALL omstr(coeff1)
         CALL omstr(coeff2)
         CALL omstr(coeff3)
         CALL omstr(coeff4)
         CALL omstr(alk)
         CALL omstr(TIc)
         sgrp = 2
         CALL omsg(MEssu, MSgfl, sclu, sgrp, PHecnt(2))

         !         set printing option for internal variables in the ph
         !         solution 1
         phdbfg = 1

         CALL phcalc(phdbfg, PHcnt, coeff1, coeff2, coeff3, coeff4, MEssu, hest1, hllim1, hulim1, &
               & PH, convfg, hplus)

      END IF

      !       calculate co2 concentration (molar)
      CO2 = TIc / (1.0 + k1equ / hplus + k1equ * k2equ / (hplus**2))

      !       convert tic, co2, and alk from moles/liter to mg/liter
      TIc = TIc * 12000.0
      CO2 = CO2 * 12000.0
      alk = alk * 50000.0
   ELSE
      !       reach/res has gone dry during the interval; set ph
      !       equal to an undefined value
      PH = -1.0E30
      INvco2 = 0.0
      ZOoco2 = 0.0
      PHyco2 = 0.0
      BAlco2 = 0.0
      BOdco2 = 0.0
      BEnco2 = 0.0
      TOtco2 = INvco2 + ZOoco2 + PHyco2 + BAlco2 + BOdco2 + BEnco2
   END IF

END SUBROUTINE phcarb


SUBROUTINE phcalc(Phdbfg, Phcnt, Coeff1, Coeff2, Coeff3, Coeff4, Messu, Hest, Hllim, Hulim, Ph, &
      & Convfg, Hplus)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate ph

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Phdbfg
   INTEGER, INTENT(IN) :: Phcnt
   REAL, INTENT(IN) :: Coeff1
   REAL, INTENT(IN) :: Coeff2
   REAL, INTENT(IN) :: Coeff3
   REAL, INTENT(IN) :: Coeff4
   INTEGER, INTENT(IN) :: Messu
   REAL, INTENT(INOUT) :: Hest
   REAL, INTENT(INOUT) :: Hllim
   REAL, INTENT(INOUT) :: Hulim
   REAL, INTENT(OUT) :: Ph
   INTEGER, INTENT(INOUT) :: Convfg
   REAL, INTENT(OUT) :: Hplus

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PHDBFG - ???
   !     PHCNT  - ???
   !     COEFF1 - ???
   !     COEFF2 - ???
   !     COEFF3 - ???
   !     COEFF4 - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     HEST   - ???
   !     HLLIM  - ???
   !     HULIM  - ???
   !     PH     - ???
   !     CONVFG - ???
   !     HPLUS  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: count
   REAL :: dfdh, quadh

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Phdbfg == 1) THEN
      WRITE(Messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(" * ", 6X, "HEST     QUADH      DFDH     HLLIM     HULIM     HPLUS", 20X, &
            " *")
   END IF

   Convfg = 0
   count = 1
   Loop_1_1: DO

      !     dountil count> phcnt or convfg= 1

      !       evaluate quadratic and slope for solution equation
      quadh = (((Hest + Coeff1) * Hest + Coeff2) * Hest + Coeff3) * Hest + Coeff4
      dfdh = ((4.0 * Hest + 3.0 * Coeff1) * Hest + 2.0 * Coeff2) * Hest + Coeff3
      count = count + 1

      IF (dfdh <= 0.0) THEN
         !         slope of solution equation is zero or negative; solution
         !         for hplus is not meaningful for such a slope; update
         !         values for hllim, hulim, and hest to force convergence

         IF (quadh < 0.0) THEN
            IF (Hest >= Hllim) THEN
               Hllim = Hest
               Hest = 10.0 * Hest
            END IF
         ELSE IF (Hest <= Hulim) THEN
            Hulim = Hest
            Hest = 0.10 * Hest
         END IF

         IF (Phdbfg == 1) WRITE(Messu, 99002) Hest, quadh, dfdh, Hllim, Hulim
      ELSE
         !         calculate new hydrogen ion concentration
         Hplus = Hest - quadh / dfdh

         IF ((abs(Hplus - Hest) / Hplus) <= 0.10) THEN
            !           solution for hplus is complete; drop out of dountil
            !           loop by turning on convergence indicator flag
            Convfg = 1
            !           difference between posterior estimate and prior
            !           estimate is greater than 10 percent; adjust prior
            !           estimate for next iteration

         ELSE IF (Hplus <= Hllim) THEN
            !             assign value midway between prior estimate and
            !             lower limit to prior estimate for next iteration
            Hest = (Hest + Hllim) / 2.0
         ELSE IF (Hplus >= Hulim) THEN
            !               assign value midway between prior estimate and
            !               upper limit to prior estimate for next iteration
            Hest = (Hest + Hulim) / 2.0
         ELSE
            !               assign value of posterior estimate to prior
            !               estimate for next iteration
            Hest = Hplus
         END IF

         IF (Phdbfg == 1) WRITE(Messu, 99002) Hest, quadh, dfdh, Hllim, Hulim, Hplus
      END IF
      IF (count > Phcnt .OR. Convfg == 1) THEN

         !     calculate ph
         Ph = -log10(Hplus)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1
   99002 FORMAT(" * ", 1P6E10.3, 20X, " *")

END SUBROUTINE phcalc


SUBROUTINE phacc(Frmrow, Torow)
   USE hspf_scratch_crhph, ONLY: &
         nexits, &
         phcf1, &
         phcf2, &
         phcf3, &
         phif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes in subroutine group phcarb for printout

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHCARB2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i2, i7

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
   CALL accvec(i2, PHif(1, Frmrow), PHif(1, Torow))
   CALL accvec(i2, PHcf1(1, Frmrow), PHcf1(1, Torow))
   CALL accvec(i7, PHcf3(1, Frmrow), PHcf3(1, Torow))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      DO i = 1, 2
         CALL accvec(NExits, PHcf2(1, i, Frmrow), PHcf2(1, i, Torow))
      END DO
   END IF

END SUBROUTINE phacc


SUBROUTINE phprt(Lev, Printu, Facta, Factb, Fluxid, Unitfg, Binu)
   USE hspf_scratch_crhph, ONLY: &
         bflag, &
         datim, &
         nexits, &
         pflag, &
         phcf1, &
         phcf2, &
         phcf3, &
         phif, &
         phst, &
         rchno
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert quantities from internal to external units and print
   !     out results

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   REAL, INTENT(IN) :: Facta
   REAL, INTENT(IN) :: Factb
   CHARACTER(4), INTENT(IN) :: Fluxid
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     FACTA  - ???
   !     FACTB  - ???
   !     FLUXID - ???
   !     UNITFG - output units   1-english, 2-metric
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHCARB2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: acnt, i, i0, i1, i2, i6, ix, j, jlen
   REAL, DIMENSION(14 + NExits * 2) :: aprint
   CHARACTER(8), DIMENSION(6) :: ccflx3
   CHARACTER(256), DIMENSION(14 + NExits * 2) :: chead
   INTEGER, DIMENSION(14 + NExits * 2) :: clen
   CHARACTER(8), DIMENSION(3) :: cphst
   CHARACTER(1), DIMENSION(2) :: cstr
   INTEGER, DIMENSION(5) :: exdat
   REAL, DIMENSION(2) :: pcflx1, piflx
   REAL, DIMENSION(5, 2) :: pcflx2
   REAL, DIMENSION(6) :: pcflx3
   REAL :: tcflx3

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL binhed, binrec, exdate, intchr, trnvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Note: local arrays have same dimensions as corresponding arrays
   !      in osv, except for dropping of dimension lev, where applicable

   i0 = 0
   i1 = 1
   i2 = 2
   i6 = 6

   !     initialize array counter for binary printout, store variable
   !     names in local strings for use in building binary headers
   acnt = 0
   cphst(1) = "TIC"
   cphst(2) = "CO2"
   cphst(3) = "PH"
   ccflx3(1) = "CO2-BODDEC"
   ccflx3(2) = "CO2-PHYTO"
   ccflx3(3) = "CO2-ZOO"
   ccflx3(4) = "CO2-BENTHAL"
   ccflx3(5) = "CO2-BENTHIC"
   ccflx3(6) = "CO2-INVAS"

   !     convert variables to external units

   !     Rchres-wide variables

   !     inflow fluxes
   CALL trnvec(i2, PHif(1, Lev), Facta, Factb, piflx)

   !     computed fluxes
   CALL trnvec(i2, PHcf1(1, Lev), Facta, Factb, pcflx1)
   CALL trnvec(i6, PHcf3(1, Lev), Facta, Factb, pcflx3)
   tcflx3 = pcflx3(1) + pcflx3(2) + pcflx3(3) + pcflx3(4) + pcflx3(5) + pcflx3(6)

   IF (NExits > 1) THEN
      !       exit-specific variables
      DO i = 1, 2
         CALL trnvec(NExits, PHcf2(1, i, Lev), Facta, Factb, pcflx2(1, i))
      END DO
   END IF

   !     do printout on unit printu
   IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
      WRITE(Printu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " *** PHCARB ***")

      WRITE(Printu, 99002)
      99002 FORMAT(/, "   STATE VARIABLES", 20X, "TIC       CO2        PH")
      WRITE(Printu, 99003)
      99003 FORMAT(" ", 30X, 2(6X, "MG/L"))
      WRITE(Printu, 99004) PHst
      99004 FORMAT(" ", 30X, 3(1PE10.3))

      IF (NExits > 1) THEN
         WRITE(Printu, 99005)
         99005 FORMAT(/, "   FLUXES", 27X, "TOTAL     TOTAL", "    INDIVIDUAL GATE OUTFLOWS")
         WRITE(Printu, 99006)(j, j = 1, NExits)

         WRITE(Printu, 99007) Fluxid
         99007 FORMAT(/, "     INORGANIC CARBON (", a3, ")", 10X, "ITIC     ROTIC", 16X, "OTIC")
         WRITE(Printu, 99008) piflx(1), pcflx1(1), (pcflx2(j, 1), j = 1, NExits)

         WRITE(Printu, 99009) Fluxid
         99009 FORMAT(/, "     CARBON DIOXIDE (", a3, ")", 12X, "ICO2     ROCO2", 16X, "OCO2")
         WRITE(Printu, 99008) piflx(2), pcflx1(2), (pcflx2(j, 2), j = 1, NExits)
      ELSE
         WRITE(Printu, 99010)
         99010 FORMAT(/, "   FLUXES", 27X, "TOTAL     TOTAL")
         WRITE(Printu, 99006)

         WRITE(Printu, 99011) Fluxid
         99011 FORMAT(/, "     INORGANIC CARBON (", a3, ")", 10X, "ITIC     ROTIC")
         WRITE(Printu, 99008) piflx(1), pcflx1(1)

         WRITE(Printu, 99012) Fluxid
         99012 FORMAT(/, "     CARBON DIOXIDE (", a3, ")", 12X, "ICO2     ROCO2")
         WRITE(Printu, 99008) piflx(2), pcflx1(2)
      END IF

      WRITE(Printu, 99013)
      99013 FORMAT(/, 60X, "PHYTO         ZOO       BENAL     BENTHIC", "         CO2")
      WRITE(Printu, 99014) Fluxid
      99014 FORMAT("   OTHER CO2 GAINS/LOSSES (", a3, ")", 5X, "TOTAL", &
            &"   BOD DECAY      GROWTH        RESP      GROWTH", "     RELEASE    INVASION")
      WRITE(Printu, 99015) tcflx3, pcflx3
      99015 FORMAT(7X, "(POS. INDICATES GAIN)", 3X, 7(1PE10.3, 2X))
   END IF
   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      DO i = 1, 3
         acnt = acnt + 1
         aprint(acnt) = PHst(i)
         chead(acnt) = cphst(i)
         IF (i < 3) chead(acnt) = trim(chead(acnt)) // "-CONC"
         clen(acnt) = len_trim(chead(acnt))
      END DO
      acnt = acnt + 1
      aprint(acnt) = piflx(1)
      chead(acnt) = "TIC-IN"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pcflx1(1)
      chead(acnt) = "TIC-OUT"
      clen(acnt) = len_trim(chead(acnt))
      IF (NExits > 1) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = pcflx2(i, 1)
            chead(acnt) = "TIC-OUT-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      acnt = acnt + 1
      aprint(acnt) = piflx(2)
      chead(acnt) = "CO2-IN"
      clen(acnt) = len_trim(chead(acnt))
      acnt = acnt + 1
      aprint(acnt) = pcflx1(2)
      chead(acnt) = "CO2-OUT"
      clen(acnt) = len_trim(chead(acnt))
      IF (NExits > 1) THEN
         DO i = 1, NExits
            CALL intchr(i, i2, i1, jlen, cstr)
            acnt = acnt + 1
            aprint(acnt) = pcflx2(i, 2)
            chead(acnt) = "CO2-OUT-EXIT"
            DO ix = 1, jlen
               chead(acnt) = trim(chead(acnt)) // cstr(ix)
            END DO
            clen(acnt) = len_trim(chead(acnt))
         END DO
      END IF
      acnt = acnt + 1
      aprint(acnt) = tcflx3
      chead(acnt) = "CO2-TOTPROCFLUX"
      clen(acnt) = len_trim(chead(acnt))
      DO i = 1, 6
         acnt = acnt + 1
         aprint(acnt) = pcflx3(i)
         chead(acnt) = ccflx3(i)
         clen(acnt) = len_trim(chead(acnt))
      END DO
   END IF

   IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
      !       write binary output
      CALL exdate(DAtim, exdat)
      IF (BFlag(10) > 0) THEN
         !         at start of run, write the header
         !         WRITE (BINU) I0,'RCHRES  ',RCHNO,'PHCARB  ',
         !    1          (CLEN(I),(CHEAD(I)(J:J),J=1,CLEN(I)),I=1,ACNT)
         CALL binhed(Binu, "RCHRES  ", RChno, "PHCARB  ", acnt, clen, chead)
         !         set bflag to negative to not write headers anymore
         BFlag(10) = -BFlag(10)
      END IF
      !       WRITE (BINU) I1,'RCHRES  ',RCHNO,'PHCARB  ',UNITFG,
      !    1               LEV,(EXDAT(J),J=1,5),(APRINT(J),J=1,ACNT)
      CALL binrec(Binu, "RCHRES  ", RChno, "PHCARB  ", Unitfg, Lev, exdat, acnt, aprint)
   END IF
   99006 FORMAT(" ", 34X, "INFLOW   OUTFLOW", 5I10)
   99008 FORMAT(" ", 30X, 7(1PE10.3))

END SUBROUTINE phprt


SUBROUTINE phrb
   USE hspf_scratch_crhph, ONLY: &
         ivl1, &
         nexits, &
         phcf1, &
         phcf1x, &
         phcf2, &
         phcf2x, &
         phcf3, &
         phcf3x, &
         phif, &
         rcphfp
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle subroutine group phcarb

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHCARB2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 2
      IF (PHcf1x(i) >= 1) PAd(PHcf1x(i) + IVl1) = PHcf1(i, 1)
      IF (RCphfp(i) >= 1) PAd(RCphfp(i) + IVl1) = PHif(i, 1)
   END DO

   IF (NExits > 1) THEN
      DO j = 1, 2
         DO i = 1, NExits
            IF (PHcf2x(i, j) >= 1) PAd(PHcf2x(i, j) + IVl1) = PHcf2(i, j, 1)
         END DO
      END DO
   END IF

   DO i = 1, 7
      IF (PHcf3x(i) >= 1) PAd(PHcf3x(i) + IVl1) = PHcf3(i, 1)
   END DO

END SUBROUTINE phrb


SUBROUTINE phrp
   USE hspf_scratch_crhph, ONLY: &
         ivl1, &
         phst, &
         phstx, &
         satcfp, &
         satco2
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Handle subroutine group phcarb

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PHCARB2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, 3
      IF (PHstx(i) >= 1) PAd(PHstx(i) + IVl1) = PHst(i)
   END DO
   IF (SAtcfp >= 1) PAd(SAtcfp + IVl1) = SAtco2

END SUBROUTINE phrp


SUBROUTINE phrst(Lev)
   USE hspf_scratch_crhph, ONLY: &
         nexits, &
         phcf1, &
         phcf2, &
         phcf3, &
         phif
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux and state variables for subroutine group phcarb

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- scrtch, version phcarb2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i2, i7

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
   CALL setvec(i2, 0.0, PHif(1, Lev))
   CALL setvec(i2, 0.0, PHcf1(1, Lev))
   CALL setvec(i7, 0.0, PHcf3(1, Lev))

   IF (NExits > 1) THEN
      !       handle flux groups dealing with individual exit gates
      DO i = 1, 2
         CALL setvec(NExits, 0.0, PHcf2(1, i, Lev))
      END DO
   END IF

END SUBROUTINE phrst
