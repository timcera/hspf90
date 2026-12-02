SUBROUTINE prchre(Ndelt, Sdatim, Ndamon, Emfg, Maxosv, Osvkey)
   USE hspf_crintp_storage, ONLY: &
         file => crinv2_file, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg
   USE hspf_scratch_crhge, ONLY: &
         acidfg, &
         adfg, &
         consfg, &
         gqfg, &
         htfg, &
         hydrfg, &
         messu, &
         msgfl, &
         oxfg, &
         sedfg, &
         uunits
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the input for the rchres module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(INOUT) :: Osvkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDELT  - simulation time interval in minutes
   !     SDATIM - starting date/time
   !     NDAMON - no. of days in each month of calendar year
   !     EMFG   - english/metric units flag (english-1,metric-2)
   !     MAXOSV - maximum size of osv
   !     OSVKEY - last osv file record written

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RGEN1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, last, lev, osvknd, osvkst, osvrec

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL pacid, padcal, pcons, pgqual, phtrch, phydr, prgen, prqual, psed, putosv, rchrst

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (REsmfg/=1) THEN
      !       read the general part of the osv from osvfl
      !       - not implemented in this release of hspf
      !       initialize the entire osv area
      DO i = 1, Maxosv
         IPad(i) = -999
      END DO
   END IF

   !     file units in use by this opertation
   MEssu = FIle(1)
   MSgfl = FIle(15)

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99001) OPtno, Ndelt

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", 132("+"), /, " PROCESSING RCHRES NO:", i4, "     TIME STEP(DELT):", i5, &
            &"  MINS")
   END IF

   !     minimum size of osv for this operation
   osvrec = 1

   !     process the general input
   CALL prgen(Ndelt, Sdatim, Ndamon, last)
   IF (OUtlev > 1) WRITE(MEssu, 99003)
   !     put english/metric units flag into rchres common
   UUnits = Emfg

   IF (REsmfg == 1) THEN
      !       read in the rest of the osv from osvfl
      !       - not implemented in this release of hspf
   END IF

   !     input for section hydr
   IF (HYdrfg == 1 .OR. HYdrfg == 2) THEN
      CALL phydr
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 27)
   END IF

   !     adcalc
   IF (ADfg == 1 .OR. ADfg == 2) THEN
      CALL padcal
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 27)
   END IF

   !     cons
   IF (COnsfg == 1) THEN
      CALL pcons
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 29)
   END IF

   !     htrch
   IF (HTfg == 1) THEN
      CALL phtrch(osvrec)
      IF (OUtlev > 1) WRITE(MEssu, 99003)
   END IF

   !     sedtrn
   IF (SEdfg > 0) THEN
      CALL psed
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 31)
   END IF

   !     gqual
   IF (GQfg > 0) THEN
      CALL pgqual(osvrec)
      IF (OUtlev > 1) WRITE(MEssu, 99003)
   END IF

   !     oxrx
   IF (OXfg > 0) THEN
      CALL prqual(osvrec)
      IF (OUtlev > 1) WRITE(MEssu, 99003)
   END IF

   !     acidph
   IF (ACidfg == 1) THEN
      CALL pacid
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 46)
   END IF

   !     set flux accumulators to zero
   DO lev = 2, 5
      CALL rchrst(lev)
   END DO

   !     write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   OPntab(7, OPno) = osvkst
   OPntab(8, OPno) = osvknd
   Osvkey = osvknd

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99002) OPtno
      99002 FORMAT(/, " FINISHED PROCESSING RCHRES NO. ", i4, /, " ", 132("+"))
   END IF
   99003 FORMAT(" ", 132("-"))

END SUBROUTINE prchre


SUBROUTINE prgen(Ndelt, Sdatim, Ndamon, Last)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         opno => crinv2_opno, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev
   USE hspf_scratch_crhge, ONLY: &
         adfg, &
         asvec, &
         bflag, &
         bivl, &
         byrend, &
         datim, &
         dayfg, &
         delt, &
         delt60, &
         delts, &
         hrfg, &
         lkfg, &
         messu, &
         mon, &
         msgfl, &
         nday, &
         ndays, &
         nexits, &
         nxtmon, &
         pflag, &
         pivl, &
         pivlno, &
         pyrend, &
         rchbfg, &
         rchid, &
         rchno, &
         rchpfg, &
         spivl, &
         spopno, &
         stfg, &
         unit, &
         yr
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the general input for the rchres module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(OUT) :: Last

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDELT  - simulation time interval in minutes
   !     SDATIM - starting date/time
   !     NDAMON - no. of days in each month of calendar year
   !     LAST   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RGEN1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: errfg, i, i0, i1, i10, i12, i13, i1440, i2, i3, i4, j, jlkdum, l, pdelt, sclu, sgrp
   INTEGER, DIMENSION(13) :: ival

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hsckfl, hsckflx, itable, omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 340
   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i10 = 10
   i12 = 12
   i13 = 13
   i1440 = 1440

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING GENERAL INPUT")
   END IF

   !     incorporate information obtained from global
   !     and opn sequence blocks
   RChno = OPtno
   DElt = Ndelt
   DElt60 = DElt / 60.0
   DElts = DElt * 60.0

   DO j = 1, 5
      DAtim(j) = Sdatim(j)
   END DO

   NDays = daymnh(YR, MOn, Ndamon)
   DO j = 1, 12
      NDay(j) = Ndamon(j)
   END DO

   HRfg = 1
   DAyfg = 1
   PIvlno = 0
   STfg = 1
   SPivl = 0
   SPopno = OPno

   IF (MOn < 12) THEN
      NXtmon = MOn + 1
   ELSE
      NXtmon = 1
   END IF

   !     process active sections vector
   CALL itable(i1, i1, i10, i1, ASvec)

   !     make separate activity flag for acidph
   ASvec(11) = 0
   IF (ASvec(10) == 2) THEN
      ASvec(10) = 0
      ASvec(11) = 1
   ELSE IF (ASvec(10) == 3) THEN
      ASvec(10) = 1
      ASvec(11) = 1
   END IF

   !     find the highest numbered active section
   Last = 0
   DO l = 1, 11
      IF (ASvec(l) > 0) Last = l
   END DO

   IF (Last == 0) THEN
      !       error - there are no active sections
      CALL omsti(RChno)
      sgrp = 27
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   !     check validity of active sections vector
   IF (Last > 2) THEN
      !       one or more "quality" sections are active
      IF (ADfg == 0) THEN
         !         error - section adcalc must be active if one or
         !         more quality sections are active
         sgrp = 28
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF

      !       check flags in rqual sections for consistency
      errfg = 0
      DO i = 1, 3
         IF (ASvec(11 - i) == 1 .AND. ASvec(10 - i) == 0) errfg = 1
      END DO

      IF (errfg == 1) THEN
         !         error - if any section of rqual is active, then all
         !         preceding sections of rqual must also be active
         sgrp = 29
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   !     process print - info
   CALL itable(i2, i1, i12, i1, ival)

   DO i = 1, 10
      PFlag(i) = ival(i)
   END DO

   !     pflag for acidph is same as for phcarb (not input separately)
   PFlag(11) = PFlag(10)

   PIvl = ival(11)
   PYrend = ival(12)

   !     set printout levels for active sections to 6
   !     and find the minimum level
   RChpfg = 6
   DO i = 1, 11
      IF (ASvec(i) == 0) PFlag(i) = 6
      jlkdum = PFlag(i)
      RChpfg = min0(RChpfg, jlkdum)
   END DO

   IF (RChpfg == 2) THEN
      !       check pivl for validity
      pdelt = PIvl * Ndelt
      IF (mod(i1440, pdelt)/=0) THEN
         !         error - printout frequency, as implied by
         !         pivl, must be an integer fraction of a day
         CALL omsti(OPtno)
         CALL omsti(pdelt)
         sgrp = 30
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   !     process binary - info
   CALL itable(i3, i1, i12, i1, ival)

   DO i = 1, 10
      BFlag(i) = ival(i)
   END DO

   !     bflag for acidph is same as for phcarb (not input separately)
   BFlag(11) = BFlag(10)

   BIvl = ival(11)
   BYrend = ival(12)

   !     set output levels for active sections to 6
   !     and find the minimum level
   RChbfg = 6
   DO i = 1, 11
      IF (ASvec(i) == 0) BFlag(i) = 6
      jlkdum = BFlag(i)
      RChbfg = min0(RChbfg, jlkdum)
   END DO

   IF (RChbfg == 2) THEN
      !       check bivl for validity
      pdelt = BIvl * Ndelt
      IF (mod(i1440, pdelt)/=0) THEN
         !         error - printout frequency, as implied by
         !         bivl, must be an integer fraction of a day
         CALL omsti(OPtno)
         CALL omsti(pdelt)
         sgrp = 31
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   !     process table - type gen-info
   CALL itable(i4, i1, i13, i1, ival)
   DO j = 1, 5
      RChid(j) = ival(j)
   END DO

   NExits = ival(6)
   DO j = 1, 4
      UNit(j + 1) = ival(j + 6)
   END DO
   DO j = 1, 2
      UNit(j + 5) = ival(j + 11)
   END DO

   !     check output files - if not open,
   !     then open them with a standard name
   DO j = 4, 5
      IF (UNit(j) > 0) CALL hsckfl(UNit(j))
   END DO
   DO j = 6, 7
      IF (UNit(j) > 0) CALL hsckflx(i0, UNit(j))
   END DO

   LKfg = ival(11)

   !     check for error where bivl <> pivl
   IF ((UNit(6)/=0 .OR. UNit(7)/=0) .AND. (UNit(4)/=0 .OR. UNit(5)/=0)) THEN
      IF (BIvl/=PIvl) THEN
         !         error - bivl must equal pivl
         CALL omsti(BIvl)
         CALL omsti(PIvl)
         sgrp = 32
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   IF (OUtlev > 1) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING GENERAL INPUT")
   END IF

END SUBROUTINE prgen


SUBROUTINE rchres(Stivl, Width, Fstcal)
   USE hspf_scratch_crhge, ONLY: &
         acidfg, &
         adfg, &
         consfg, &
         datim, &
         dayfg, &
         delt, &
         edayfg, &
         emonfg, &
         epyrfg, &
         gqfg, &
         hrfg, &
         htfg, &
         hydrfg, &
         ivl, &
         ivl1, &
         messu, &
         msgfl, &
         nday, &
         ndays, &
         nxtmon, &
         oxfg, &
         pivl, &
         pivlno, &
         pyrend, &
         rchbfg, &
         rchno, &
         rchpfg, &
         sedfg, &
         spafp, &
         spaknd, &
         spivl, &
         spnund, &
         spopno, &
         spout, &
         stfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate hydrological and/or water quality processes for a
   !     reach/mixed reservoir for one INSPAN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Fstcal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - of inpad
   !     WIDTH  - inpad width
   !     FSTCAL - flag indicating first interval of run

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RGEN2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: idelt

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA optyp/"RCHRES"/

   !  + + + EXTERNALS + + +
   EXTERNAL acidph, adcalc, addtim, cons, gqual, htrch, hydr, hyirst, rbarot, rprint, rptot, &
         & rqual, sedtrn, specl, upquan

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IVl = Stivl - 1
   IVl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))

   !       put initial values of point-valued time series into INPAD
   IF (Stivl == 1) CALL rptot

   !     time loop
   DO IVl = Stivl, Width + Stivl - 1
      IVl1 = IVl + 1
      SPivl = SPivl + 1
      !       increment time and set time-related flags
      CALL addtim(idelt, NDay, PIvl, PYrend, DAtim, PIvlno, NDays, NXtmon, HRfg, DAyfg, EDayfg, &
            & EMonfg, EPyrfg)
      !       hour and day flags are always set on in first interval, to
      !       force calculation of intermittently computed values
      IF (STfg == 1) THEN
         !         first interval of run
         STfg = 0
         HRfg = 1
         DAyfg = 1
      END IF

      !         special actions are being taken and there is at least one left
      IF (SPafp > 0 .AND. SPafp <= SPaknd) CALL specl(optyp, RChno, SPaknd, SPopno, DAtim, MEssu, &
            & MSgfl, SPivl, SPout, SPnund, SPafp)

      !       perform the simulation
      IF (HYdrfg == 1 .OR. HYdrfg == 2) CALL hydr

      IF (ADfg == 1 .OR. ADfg == 2) THEN
         CALL adcalc

         IF (COnsfg == 1) CALL cons

         IF (HTfg == 1) CALL htrch

         IF (SEdfg > 0) CALL sedtrn

         IF (GQfg > 0) CALL gqual

         IF (OXfg > 0) CALL rqual

         IF (ACidfg == 1) CALL acidph(Fstcal)
      END IF

      !       output time series
      CALL rptot
      CALL rbarot

      !       handle flux accumulation, printout
      IF ((RChpfg < 6) .OR. (RChbfg < 6)) CALL rprint

      !         reset current irrigation values if used
      IF (HYdrfg == 1 .OR. HYdrfg == 2) CALL hyirst

      !       update pipes for user-defined variable quantities
      CALL upquan(SPivl, SPopno)

   END DO

END SUBROUTINE rchres


SUBROUTINE rbarot
   USE hspf_scratch_crhge, ONLY: &
         acidfg, &
         consfg, &
         gqfg, &
         htfg, &
         hydrfg, &
         nutfg, &
         oxfg, &
         phfg, &
         plkfg, &
         sedfg
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL acidrb, consrb, gqrb, htrb, hydrrb, nutrb, oxrb, phrb, plkrb, sedrb

   !  + + + PURPOSE + + +
   !     Place the current values of all bar-valued output
   !     time series in the INPAD.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (HYdrfg == 1 .OR. HYdrfg == 2) CALL hydrrb

   IF (COnsfg == 1) CALL consrb

   IF (HTfg == 1) CALL htrb

   IF (SEdfg > 0) CALL sedrb

   IF (GQfg > 0) CALL gqrb

   IF (OXfg > 0) THEN
      CALL oxrb

      IF (NUtfg > 0) THEN
         CALL nutrb

         IF (PLkfg > 0) THEN
            CALL plkrb

            IF (PHfg == 1) CALL phrb
         END IF
      END IF
   END IF

   IF (ACidfg == 1) CALL acidrb

END SUBROUTINE rbarot


SUBROUTINE rchacc(Frmrow, Torow)
   USE hspf_scratch_crhge, ONLY: &
         acidfg, &
         consfg, &
         gqfg, &
         htfg, &
         hydrfg, &
         nutfg, &
         oxfg, &
         phfg, &
         plkfg, &
         sedfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for output from all active sections
   !       (Don't make assumptions about use of output, just do it
   !        jlk 4/28/2005)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL aciacc, conacc, gqacc, htacc, hydacc, nutacc, oxacc, phacc, plkacc, sedacc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !       section hydr is active
   IF (HYdrfg == 1 .OR. HYdrfg == 2) CALL hydacc(Frmrow, Torow)

   !     section ADCALC has no printout fluxes

   !       section cons is active
   IF (COnsfg == 1) CALL conacc(Frmrow, Torow)

   !       section htrch is active
   IF (HTfg == 1) CALL htacc(Frmrow, Torow)

   !       section sedtrn is active
   IF (SEdfg > 0) CALL sedacc(Frmrow, Torow)

   !       section gqual is active
   IF (GQfg > 0) CALL gqacc(Frmrow, Torow)

   IF (OXfg > 0) THEN
      !       section oxrx is active
      CALL oxacc(Frmrow, Torow)

      IF (NUtfg > 0) THEN
         !         section nutrx is active
         CALL nutacc(Frmrow, Torow)

         IF (PLkfg > 0) THEN
            !           section plank is active
            CALL plkacc(Frmrow, Torow)

            !             section phcarb is active
            IF (PHfg == 1) CALL phacc(Frmrow, Torow)
         END IF
      END IF
   END IF

   !       section acidph is active
   IF (ACidfg == 1) CALL aciacc(Frmrow, Torow)

END SUBROUTINE rchacc


SUBROUTINE rchprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_crhge, ONLY: &
         acidfg, &
         bflag, &
         consfg, &
         gqfg, &
         htfg, &
         hydrfg, &
         nutfg, &
         oxfg, &
         pflag, &
         phfg, &
         plkfg, &
         sedfg, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform printout and continuity checks for module RCHRES.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Unitfg
   INTEGER, INTENT(IN) :: Lev
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(IN) :: Binu

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UNITFG - output units   1-english, 2-metric
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)
   !     PRINTU - fortran unit number on which to print output
   !     BINU   - fortran unit number on which to write binary output

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RGEN2 + + +

   !  + + + SAVES + + +
   CHARACTER(4), DIMENSION(2), SAVE :: rqflid

   !  + + + LOCAL VARIABLES + + +
   REAL :: facta, factb
   CHARACTER(4) :: fluxid
   INTEGER :: lbinu, lprtu

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA rqflid/"LBS ", "KG  "/

   !  + + + EXTERNALS + + +
   EXTERNAL aciprt, conprt, gqprt, htprt, hydprt, nutprt, oxprt, phprt, plkprt, sedprt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (HYdrfg == 1 .OR. HYdrfg == 2) THEN
      !       section hydr is active
      IF (Printu > 0 .AND. PFlag(1) <= Lev) THEN
         lprtu = Printu
      ELSE
         lprtu = 0
      END IF
      IF (Binu > 0 .AND. abs(BFlag(1)) <= Lev) THEN
         lbinu = Binu
      ELSE
         lbinu = 0
      END IF
      !         section hydr produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL hydprt(Unitfg, Lev, lprtu, lbinu)
   END IF

   IF (COnsfg == 1) THEN
      !       section cons is active
      IF (Printu > 0 .AND. PFlag(3) <= Lev) THEN
         lprtu = Printu
      ELSE
         lprtu = 0
      END IF
      IF (Binu > 0 .AND. abs(BFlag(3)) <= Lev) THEN
         lbinu = Binu
      ELSE
         lbinu = 0
      END IF
      !         section cons produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL conprt(Lev, lprtu, Unitfg, lbinu)
   END IF

   IF (HTfg == 1) THEN
      !       section htrch is active
      IF (Printu > 0 .AND. PFlag(4) <= Lev) THEN
         lprtu = Printu
      ELSE
         lprtu = 0
      END IF
      IF (Binu > 0 .AND. abs(BFlag(4)) <= Lev) THEN
         lbinu = Binu
      ELSE
         lbinu = 0
      END IF
      !         section htrch produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL htprt(Unitfg, Lev, lprtu, lbinu)
   END IF

   IF (SEdfg > 0) THEN
      !       section sedtrn is active
      IF (Printu > 0 .AND. PFlag(5) <= Lev) THEN
         lprtu = Printu
      ELSE
         lprtu = 0
      END IF
      IF (Binu > 0 .AND. abs(BFlag(5)) <= Lev) THEN
         lbinu = Binu
      ELSE
         lbinu = 0
      END IF
      !         section sedtrn produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL sedprt(Unitfg, Lev, lprtu, lbinu)
   END IF

   IF (GQfg > 0) THEN
      !       section gqual is active
      IF (Printu > 0 .AND. PFlag(6) <= Lev) THEN
         lprtu = Printu
      ELSE
         lprtu = 0
      END IF
      IF (Binu > 0 .AND. abs(BFlag(6)) <= Lev) THEN
         lbinu = Binu
      ELSE
         lbinu = 0
      END IF
      !         section gqual produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL gqprt(Lev, lprtu, Unitfg, lbinu)
   END IF

   IF (OXfg > 0) THEN
      !       assign values to parameters used for conversion from
      !       internal to external units for section rqual - assign
      !       value to fluxid for printout
      IF (Unitfg == 1) THEN
         !         printout is in english system
         IF (UUnits == 1) THEN
            !           english to english
            facta = 6.2428E-05
            factb = 0.0
         ELSE
            !           metric to english
            facta = 2.2046E-03
            factb = 0.0
         END IF
         fluxid = rqflid(1)
      ELSE
         !         printout is in metric system
         IF (UUnits == 1) THEN
            !           english to metric
            facta = 2.8317E-05
            factb = 0.0
         ELSE
            !           metric to english
            facta = 1.0E-03
            factb = 0.0
         END IF
         fluxid = rqflid(2)
      END IF

      !       section oxrx is active
      IF (Printu > 0 .AND. PFlag(7) <= Lev) THEN
         lprtu = Printu
      ELSE
         lprtu = 0
      END IF
      IF (Binu > 0 .AND. abs(BFlag(7)) <= Lev) THEN
         lbinu = Binu
      ELSE
         lbinu = 0
      END IF
      !         section oxrx produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL oxprt(Lev, lprtu, facta, factb, fluxid, Unitfg, lbinu)

      IF (NUtfg > 0) THEN
         !         section nutrx is active
         IF (Printu > 0 .AND. PFlag(8) <= Lev) THEN
            lprtu = Printu
         ELSE
            lprtu = 0
         END IF
         IF (Binu > 0 .AND. abs(BFlag(8)) <= Lev) THEN
            lbinu = Binu
         ELSE
            lbinu = 0
         END IF
         !           section nutrx produces printout at this level
         IF (lprtu > 0 .OR. lbinu > 0) CALL nutprt(Lev, lprtu, facta, factb, fluxid, Unitfg, lbinu)

         IF (PLkfg > 0) THEN
            !           section plank is active
            IF (Printu > 0 .AND. PFlag(9) <= Lev) THEN
               lprtu = Printu
            ELSE
               lprtu = 0
            END IF
            IF (Binu > 0 .AND. abs(BFlag(9)) <= Lev) THEN
               lbinu = Binu
            ELSE
               lbinu = 0
            END IF
            !             section plank produces output at this level
            IF (lprtu > 0 .OR. lbinu > 0) CALL plkprt(Lev, lprtu, facta, factb, fluxid, Unitfg, &
                  & lbinu)

            IF (PHfg == 1) THEN
               !             section phcarb is active
               IF (Printu > 0 .AND. PFlag(10) <= Lev) THEN
                  lprtu = Printu
               ELSE
                  lprtu = 0
               END IF
               IF (Binu > 0 .AND. abs(BFlag(10)) <= Lev) THEN
                  lbinu = Binu
               ELSE
                  lbinu = 0
               END IF
               !               section phcarb produces printout at this level
               IF (lprtu > 0 .OR. lbinu > 0) CALL phprt(Lev, lprtu, facta, factb, fluxid, Unitfg, &
                     & lbinu)
            END IF
         END IF
      END IF
   END IF

   IF (ACidfg == 1) THEN
      !         section acidph is active
      IF (Printu > 0 .AND. PFlag(11) <= Lev) THEN
         lprtu = Printu
      ELSE
         lprtu = 0
      END IF
      IF (Binu > 0 .AND. abs(BFlag(11)) <= Lev) THEN
         lbinu = Binu
      ELSE
         lbinu = 0
      END IF
      !         section acidph is producing output at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL aciprt(Unitfg, Lev, lprtu, lbinu)
   END IF

END SUBROUTINE rchprt


SUBROUTINE rchrst(Lev)
   USE hspf_scratch_crhge, ONLY: &
         acidfg, &
         consfg, &
         gqfg, &
         htfg, &
         hydrfg, &
         nutfg, &
         oxfg, &
         phfg, &
         plkfg, &
         sedfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset flux accumulators and state variables used in material
   !     balance checks.
   !       (Don't make assumptions about use of accumulators,
   !        just reset them for all active sections, jlk 4/28/2005)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL acirst, conrst, gqrst, htrst, hydrst, nutrst, oxrst, phrst, plkrst, sedrst

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !       section hydr is active
   IF (HYdrfg == 1 .OR. HYdrfg == 2) CALL hydrst(Lev)

   !     section ADCALC has no printout fluxes

   !       section cons is active
   IF (COnsfg == 1) CALL conrst(Lev)

   !       section htrch is active
   IF (HTfg == 1) CALL htrst(Lev)

   !       section sedtrn is active
   IF (SEdfg > 0) CALL sedrst(Lev)

   !       section gqual is active
   IF (GQfg > 0) CALL gqrst(Lev)

   IF (OXfg > 0) THEN
      !       section oxrx is active
      CALL oxrst(Lev)

      IF (NUtfg > 0) THEN
         !         section nutrx is active
         CALL nutrst(Lev)

         IF (PLkfg > 0) THEN
            !           section plank is active
            CALL plkrst(Lev)

            !             section phcarb is active
            IF (PHfg == 1) CALL phrst(Lev)
         END IF
      END IF
   END IF

   !       section acidph is active
   IF (ACidfg == 1) CALL acirst(Lev)

END SUBROUTINE rchrst


SUBROUTINE rprint
   USE hspf_scratch_crhge, ONLY: &
         bivl, &
         bunit, &
         datim, &
         edayfg, &
         emonfg, &
         epyrfg, &
         pivl, &
         pivlno, &
         punit, &
         rchbfg, &
         rchid, &
         rchno, &
         rchpfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes, produce printed output and perform
   !     materials balance checks for RCHRES module.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: binu, i1, i2, i3, i4, i5, j, printu, unitfg
   INTEGER, DIMENSION(5) :: exdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL exdate, rchacc, rchprt, rchrst

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i5 = 5

   !     flux accumulation
   !       some printout at the pivl level is being produced, so
   !       accumulate fluxes to this level
   IF (RChpfg == 2 .OR. RChbfg == 2) CALL rchacc(i1, i2)

   !     always accumulate to the daily level
   CALL rchacc(i1, i3)

   IF (EDayfg == 1) THEN
      !       it's the last interval of the day - accumulate daily
      !       fluxes to the month level
      CALL rchacc(i3, i4)

      !         it's the last interval of the month - accumulate
      !         monthly fluxes to the year level
      IF (EMonfg == 1) CALL rchacc(i4, i5)
   END IF

   !     printout and continuity check
   DO unitfg = 1, 2
      printu = PUnit(unitfg)
      binu = BUnit(unitfg)
      IF (printu/=0 .OR. binu/=0) THEN
         !         printout is required in this set of external units.
         !         unitfg= 1 for english, 2 for metric.  printu is the
         !         fortran logical unit no. to be used for printout

         IF ((PIvlno == PIvl .AND. RChpfg == 2) .OR. (PIvlno == BIvl .AND. RChbfg == 2)) THEN
            !           it's time to handle any pivl level printout, and some
            !           is required
            !           convert hour and minute fields in date/time
            !           to external format
            CALL exdate(DAtim, exdat)
            IF (printu > 0 .AND. RChpfg == 2) THEN
               WRITE(printu, 99001) RChno, RChid, PIvl, exdat

               !     + + + OUTPUT FORMATS + + +
               99001 FORMAT("1", //, " REACH/MIXED-RESERVOIR NO.", i4, 6X, 20X, 5A4, 6X, &
                     "REPORT FOR", &
                     & i4, " INTERVALS ENDING ", i4, "/", i2, "/", i2, " ", i2, ":", i2)
            END IF
            CALL rchprt(unitfg, i2, printu, binu)
         END IF

         IF (EDayfg == 1) THEN
            IF (RChpfg <= 3 .OR. RChbfg <= 3) THEN
               !             it's time to handle daily printout
               IF (printu > 0 .AND. RChpfg <= 3) THEN
                  WRITE(printu, 99002) RChno, RChid, (DAtim(j), j = 1, 3)
                  99002 FORMAT("1", //, " REACH/MIXED-RESERVOIR NO.", i4, 6X, 20X, 5A4, 30X, &
                        &"REPORT FOR DAY ", i4, "/", i2, "/", i2)
               END IF
               CALL rchprt(unitfg, i3, printu, binu)
            END IF

            IF (EMonfg == 1) THEN
               IF (RChpfg <= 4 .OR. RChbfg <= 4) THEN
                  !               it's time to handle monthly printout
                  IF (printu > 0 .AND. RChpfg <= 4) THEN
                     WRITE(printu, 99003) RChno, RChid, (DAtim(j), j = 1, 2)
                     99003 FORMAT("1", //, " REACH/MIXED-RESERVOIR NO.", i4, 6X, 20X, 5A4, 31X, &
                           &"REPORT FOR MONTH ", i4, "/", i2)
                  END IF
                  CALL rchprt(unitfg, i4, printu, binu)
               END IF

               IF (EPyrfg == 1) THEN
                  !               it's time to handle yearly printout
                  IF (printu > 0 .AND. RChpfg <= 5) THEN
                     WRITE(printu, 99004) RChno, RChid, (DAtim(j), j = 1, 2)
                     99004 FORMAT("1", //, " REACH/MIXED-RESERVOIR NO.", i4, 6X, 20X, 5A4, 16X, &
                           &"REPORT FOR PRINTOUT YEAR ENDING ", i4, "/", i2)
                  END IF
                  CALL rchprt(unitfg, i5, printu, binu)
               END IF
            END IF
         END IF
      END IF
   END DO

   !     reset flux accumulators and state variables used in material
   !     balance checks
   !       reset any pivl level variables in use
   IF ((PIvlno == PIvl .AND. RChpfg == 2) .OR. (PIvlno == BIvl .AND. RChbfg == 2)) CALL rchrst(i2)

   IF (EDayfg == 1) THEN
      !       reset any daily variables in use
      CALL rchrst(i3)

      IF (EMonfg == 1) THEN
         !         reset any monthly variables in use
         CALL rchrst(i4)

         !           reset any yearly variables in use
         IF (EPyrfg == 1) CALL rchrst(i5)
      END IF
   END IF

END SUBROUTINE rprint


SUBROUTINE rptot
   USE hspf_scratch_crhge, ONLY: &
         acidfg, &
         consfg, &
         gqfg, &
         htfg, &
         hydrfg, &
         nutfg, &
         oxfg, &
         phfg, &
         plkfg, &
         sedfg
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL acidrp, consrp, gqrp, htrp, hydrrp, nutrp, oxrp, phrp, plkrp, sedrp

   !  + + + PURPOSE + + +
   !     Place the current values of all point-valued output
   !     time series in the INPAD.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION RGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (HYdrfg == 1 .OR. HYdrfg == 2) CALL hydrrp

   IF (COnsfg == 1) CALL consrp

   IF (HTfg == 1) CALL htrp

   IF (SEdfg > 0) CALL sedrp

   IF (GQfg > 0) CALL gqrp

   IF (OXfg > 0) THEN
      CALL oxrp

      IF (NUtfg > 0) THEN
         CALL nutrp

         IF (PLkfg > 0) THEN
            CALL plkrp

            IF (PHfg == 1) CALL phrp
         END IF
      END IF
   END IF

   IF (ACidfg == 1) CALL acidrp

END SUBROUTINE rptot
