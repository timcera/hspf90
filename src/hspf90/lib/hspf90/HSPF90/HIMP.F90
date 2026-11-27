SUBROUTINE pimpln(Outlev, Messug, Messfl, Resmfg, Ndelt, Sdatim, Ndamon, Opno, Emfg, Maxopn, &
      & Maxosv, Osvkey, Opntab, Ecount)
   USE hspf_scratch_cilge, ONLY: &
         airtfg, &
         iqalfg, &
         iwatfg, &
         iwgfg, &
         lsno, &
         messu, &
         sldfg, &
         snowfg, &
         uunits
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the input for the implnd module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Messug
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Resmfg
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(INOUT) :: Opno
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN) :: Maxopn
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(INOUT) :: Osvkey
   INTEGER, INTENT(INOUT), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OUTLEV - run interp output level
   !     MESSUG - file unit to write messages onto
   !     MESSFL - message file unit number
   !     RESMFG - resume mode flag (1-ON)
   !     NDELT  - simulation time interval in minutes
   !     SDATIM - starting date/time
   !     NDAMON - no. of days in each month of calendar year
   !     OPNO   - where we are in operation table array
   !     EMFG   - english/metric units flag (english-1,metric-2)
   !     MAXOPN - maximum number of operations
   !     MAXOSV - maximum size of osv
   !     OSVKEY - key to where we are in OSV file
   !     OPNTAB - operation table array
   !     ECOUNT - count of run interp errors

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IGEN1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, lev, osvknd, osvkst, osvrec

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL imprst, patemp, pigen, piqual, piwatr, piwtgs, psnow, psolid, putosv

   !     + + + HISTORY + + +
   !     06/22/2004  BRB fixed error in IWTGAS when OUTLEV <= 1

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Outlev > 0) THEN
      WRITE(Messug, 99001) Opntab(3, Opno), Ndelt

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", 132("+"), /, " PROCESSING IMPERVIOUS LAND-SEGMENT NO:", i4, &
            &"     TIME STEP(DELT):", i5, "  MINS")
   END IF

   IF (Resmfg == 0) THEN
      !       initialize the entire osv area
      DO i = 1, Maxosv
         IPad(i) = -999
      END DO
   END IF

   !     save a local copy of where to store messages
   MEssu = Messug
   !     id for this implnd
   LSno = Opntab(3, Opno)
   !     minimum size of osv for this operation
   osvrec = 1

   !     process the general input
   CALL pigen(Messfl, MEssu, Ndelt, Sdatim, Outlev, Opno, Ndamon, Ecount)
   !       section delimeter
   IF (Outlev > 1) WRITE(MEssu, 99003)
   !     put english/metric units flag into implnd common
   UUnits = Emfg

   IF (Resmfg == 1) THEN
      !       read in the rest of the osv from osvfl
      !       - not implemented in this release of hspf
   END IF

   IF (AIrtfg == 1) THEN
      !       input for section atemp
      CALL patemp
      !         section delimeter
      IF (Outlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 1)
   END IF

   IF (SNowfg == 1) THEN
      !       input for snow section
      CALL psnow
      !         section delimeter
      IF (Outlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 1)
   END IF

   IF (IWatfg == 1) THEN
      !       input for iwater section
      CALL piwatr(Outlev)
      !         section delimeter
      IF (Outlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 1)
   END IF

   IF (SLdfg == 1) THEN
      !       input for solids section
      CALL psolid(Outlev)
      !         section delimeter
      IF (Outlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 1)
   END IF

   IF (IWgfg == 1) THEN
      !       input for section iwtgas
      CALL piwtgs(Outlev)
      !         section delimeter
      IF (Outlev > 1) WRITE(MEssu, 99003)
      !       bigger osv needed
      osvrec = max(osvrec, 2)
   END IF

   IF (IQalfg == 1) THEN
      !       input for section iqual
      CALL piqual(Messfl, Outlev, Ecount)
      !         section delimeter
      IF (Outlev > 1) WRITE(MEssu, 99003)
      !       bigger osv needed
      osvrec = max(osvrec, 4)
   END IF

   !     set flux accumulators to zero
   DO lev = 2, 5
      CALL imprst(lev)
   END DO

   !     write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   Opntab(7, Opno) = osvkst
   Opntab(8, Opno) = osvknd
   Osvkey = osvknd

   IF (Outlev > 0) THEN
      !       done processing message
      WRITE(MEssu, 99002) LSno
      99002 FORMAT(/, " FINISHED PROCESSING IMPERVIOUS LAND-SEGMENT NO. ", i4, /, " ", 132("+"))
   END IF
   99003 FORMAT(" ", 132("-"))

END SUBROUTINE pimpln


SUBROUTINE pigen(Messfl, Messug, Ndelt, Sdatim, Outlev, Opno, Ndamon, Ecount)
   USE hspf_scratch_cilge, ONLY: &
         asvec, &
         bflag, &
         bivl, &
         byrend, &
         datim, &
         dayfg, &
         delt, &
         delt60, &
         hrfg, &
         impbfg, &
         imppfg, &
         lsid, &
         lsno, &
         messu, &
         mon, &
         msgfl, &
         nday, &
         ndays, &
         nxtmon, &
         pflag, &
         pivl, &
         pivlno, &
         pyrend, &
         spivl, &
         spopno, &
         stfg, &
         unit, &
         yr
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the general input for the implnd module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Messug
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Opno
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - unit number of message file
   !     MESSUG - file unit to write messages onto
   !     OPNO   - index of operation on opntab
   !     NDELT  - simulation time interval in minutes
   !     SDATIM - starting date/time
   !     OUTLEV - run interp output level
   !     NDAMON - no. of days in each month of calendar year
   !     ECOUNT - count of run interp errors

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IGEN1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i0, i1, i11, i1440, i2, i3, i4, i6, i8, j, jlkxxx, l, last, pdelt, sclu, sgrp
   INTEGER, DIMENSION(11) :: ival

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hsckfl, hsckflx, itable, omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i6 = 6
   i8 = 8
   i11 = 11
   i1440 = 1440
   MEssu = Messug
   MSgfl = Messfl
   sclu = 320

   IF (Outlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING GENERAL INPUT")
   END IF

   !     incorporate information obtained from global and opn sequence blks
   DElt = Ndelt
   DElt60 = DElt / 60.0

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
   SPopno = Opno

   IF (MOn < 12) THEN
      NXtmon = MOn + 1
   ELSE
      NXtmon = 1
   END IF

   !     process active sections vector
   CALL itable(i1, i1, i6, i1, ASvec)

   !     find the highest numbered active section
   last = 0
   DO l = 1, 6
      IF (ASvec(l) == 1) last = l
   END DO

   IF (last == 0) THEN
      !       error - there are no active sections
      CALL omsti(LSno)
      sgrp = 1
      CALL omsg(MEssu, Messfl, sclu, sgrp, Ecount)
   END IF

   !     process print - info
   CALL itable(i2, i1, i8, i1, ival)

   DO i = 1, 6
      PFlag(i) = ival(i)
   END DO
   PIvl = ival(7)
   PYrend = ival(8)

   !     set printout levels for inactive sections to 6 and find minimum lev
   IMppfg = 6
   DO i = 1, 6
      IF (ASvec(i) == 0) PFlag(i) = 6
      jlkxxx = PFlag(i)
      IMppfg = min0(IMppfg, jlkxxx)
   END DO

   IF (IMppfg == 2) THEN
      !       check pivl for validity
      pdelt = PIvl * Ndelt
      IF (mod(i1440, pdelt)/=0) THEN
         !         error - printout frequency, as implied by pivl,
         !         must be an integer fraction of a day
         CALL omsti(LSno)
         CALL omsti(pdelt)
         sgrp = 2
         CALL omsg(MEssu, Messfl, sclu, sgrp, Ecount)
      END IF
   END IF

   !     process binary - info
   CALL itable(i3, i1, i8, i1, ival)

   DO i = 1, 6
      BFlag(i) = ival(i)
   END DO
   BIvl = ival(7)
   BYrend = ival(8)

   !     set bin out levels for inactive sections to 6 and find minimum lev
   IMpbfg = 6
   DO i = 1, 6
      IF (ASvec(i) == 0) BFlag(i) = 6
      jlkxxx = BFlag(i)
      IMpbfg = min0(IMpbfg, jlkxxx)
   END DO

   IF (IMpbfg == 2) THEN
      !       check bivl for validity
      pdelt = BIvl * Ndelt
      IF (mod(i1440, pdelt)/=0) THEN
         !         error - printout frequency, as implied by bivl,
         !         must be an integer fraction of a day
         CALL omsti(LSno)
         CALL omsti(pdelt)
         sgrp = 3
         CALL omsg(MEssu, Messfl, sclu, sgrp, Ecount)
      END IF
   END IF

   !     process table - type gen-info
   CALL itable(i4, i1, i11, i1, ival)

   DO j = 1, 5
      LSid(j) = ival(j)
   END DO

   DO j = 1, 6
      UNit(j + 1) = ival(5 + j)
   END DO

   !     check output files - if not open, then open with standard name
   DO j = 4, 5
      IF (UNit(j) > 0) CALL hsckfl(UNit(j))
   END DO
   DO j = 6, 7
      IF (UNit(j) > 0) CALL hsckflx(i0, UNit(j))
   END DO

   !     check for error where bivl <> pivl
   IF ((UNit(6)/=0 .OR. UNit(7)/=0) .AND. (UNit(4)/=0 .OR. UNit(5)/=0)) THEN
      IF (BIvl/=PIvl) THEN
         !         error - bivl must equal pivl
         CALL omsti(BIvl)
         CALL omsti(PIvl)
         sgrp = 4
         CALL omsg(MEssu, MSgfl, sclu, sgrp, Ecount)
      END IF
   END IF

   IF (Outlev > 1) THEN
      !       end processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING GENERAL INPUT")
   END IF

END SUBROUTINE pigen


SUBROUTINE implnd(Stivl, Width)
   USE hspf_scratch_cilge, ONLY: &
         airtfg, &
         datim, &
         dayfg, &
         delt, &
         edayfg, &
         emonfg, &
         epyrfg, &
         hrfg, &
         impbfg, &
         imppfg, &
         iqalfg, &
         ivl, &
         ivl1, &
         iwatfg, &
         iwgfg, &
         lsno, &
         messu, &
         msgfl, &
         nday, &
         ndays, &
         nxtmon, &
         pivl, &
         pivlno, &
         pyrend, &
         sldfg, &
         snowfg, &
         spafp, &
         spaknd, &
         spivl, &
         spnund, &
         spopno, &
         spout, &
         stfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate hydrological and/or water quality processes for an
   !     impervious land-segment for one INSPAN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - of inpad
   !     WIDTH  - inpad width

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IGEN2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: idelt, ilev

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA optyp/"IMPLND"/

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, atemp, ibarot, iprint, iptot, iqrst, iqual, iwater, iwtgas, snow, solids, &
         & specl, upquan

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IVl = Stivl - 1
   IVl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))

   !       put initial values of point-valued time series into INPAD
   IF (Stivl == 1) CALL iptot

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

      IF (IQalfg == 1) THEN
         !         reset fluxes for iqual -- needs to happen before specacts -- jlk
         ilev = 1
         CALL iqrst(ilev)
      END IF

      !         special actions are being taken and there is at least one left
      IF (SPafp > 0 .AND. SPafp <= SPaknd) CALL specl(optyp, LSno, SPaknd, SPopno, DAtim, MEssu, &
            & MSgfl, SPivl, SPout, SPnund, SPafp)

      !       perform the simulation
      IF (AIrtfg == 1) CALL atemp(optyp)

      IF (SNowfg == 1) CALL snow(optyp)

      IF (IWatfg == 1) CALL iwater

      IF (SLdfg == 1) CALL solids

      IF (IWgfg == 1) CALL iwtgas

      IF (IQalfg == 1) CALL iqual

      !       output time series
      CALL iptot
      CALL ibarot

      !       handle flux accumulation, printout
      IF ((IMppfg < 6) .OR. (IMpbfg < 6)) CALL iprint

      !       update pipes for user-defined variable quantities
      CALL upquan(SPivl, SPopno)

   END DO

END SUBROUTINE implnd


SUBROUTINE ibarot
   USE hspf_scratch_cilge, ONLY: &
         iqalfg, &
         iwatfg, &
         iwgfg, &
         sldfg, &
         snowfg
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL iqalib, iwatib, iwgsib, sldib, snowpb

   !  + + + PURPOSE + + +
   !     Place the current values of all bar-valued output
   !     time series in the INPAD.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (SNowfg == 1) CALL snowpb

   IF (IWatfg == 1) CALL iwatib

   IF (SLdfg == 1) CALL sldib

   IF (IWgfg == 1) CALL iwgsib

   IF (IQalfg == 1) CALL iqalib

END SUBROUTINE ibarot


SUBROUTINE impacc(Frmrow, Torow)
   USE hspf_scratch_cilge, ONLY: &
         iqalfg, &
         iwatfg, &
         iwgfg, &
         sldfg, &
         snowfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes for output
   !       (Don't make assumptions about use of output, just do it
   !        jlk 4/28/2005)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frmrow
   INTEGER, INTENT(IN) :: Torow

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRMROW - row containing incremental flux accumulation
   !     TOROW  - flux row to be incremented

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL iqacc, iwaacc, iwgacc, sldacc, snoacc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Section atemp has no printout fluxes

   !       section snow is active
   IF (SNowfg == 1) CALL snoacc(Frmrow, Torow)

   !       section iwater is active
   IF (IWatfg == 1) CALL iwaacc(Frmrow, Torow)

   !       section solids is active
   IF (SLdfg == 1) CALL sldacc(Frmrow, Torow)

   !       section iwtgas is active
   IF (IWgfg == 1) CALL iwgacc(Frmrow, Torow)

   !       section iqual is active
   IF (IQalfg == 1) CALL iqacc(Frmrow, Torow)

END SUBROUTINE impacc


SUBROUTINE impprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_cilge, ONLY: &
         airtfg, &
         bflag, &
         iqalfg, &
         iwatfg, &
         iwgfg, &
         pflag, &
         sldfg, &
         snowfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform printout and continuity checks for module IMPLND.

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: lbinu, lprtu, operfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL airprt, iqprt, iwaprt, iwgprt, sldprt, snoprt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   operfg = 2

   IF (AIrtfg == 1) THEN
      !       section atemp is active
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
      !         section atemp produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL airprt(Unitfg, Lev, lprtu, operfg, lbinu)
   END IF

   IF (SNowfg == 1) THEN
      !       section snow is active
      IF (Printu > 0 .AND. PFlag(2) <= Lev) THEN
         lprtu = Printu
      ELSE
         lprtu = 0
      END IF
      IF (Binu > 0 .AND. abs(BFlag(2)) <= Lev) THEN
         lbinu = Binu
      ELSE
         lbinu = 0
      END IF
      !         section snow produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL snoprt(Unitfg, Lev, lprtu, operfg, lbinu)
   END IF

   IF (IWatfg == 1) THEN
      !       section iwater is active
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
      !         section iwater produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL iwaprt(Unitfg, Lev, lprtu, lbinu)
   END IF

   IF (SLdfg == 1) THEN
      !       section solids is active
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
      !         section solids produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL sldprt(Unitfg, Lev, Printu, lbinu)
   END IF

   IF (IWgfg == 1) THEN
      !       section iwtgas is active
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
      !         section iwtgas produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL iwgprt(Unitfg, Lev, Printu, lbinu)
   END IF

   IF (IQalfg == 1) THEN
      !       section iqual is active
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
      !         section iqual produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL iqprt(Unitfg, Lev, Printu, lbinu)
   END IF

END SUBROUTINE impprt


SUBROUTINE imprst(Lev)
   USE hspf_scratch_cilge, ONLY: &
         iqalfg, &
         iwatfg, &
         iwgfg, &
         sldfg, &
         snowfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Reset all flux accumulators and those state variables used
   !     in material balance checks.
   !       (Don't make assumptions about use of accumulators,
   !        just reset them for all active sections, jlk 4/28/2005)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lev

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEV    - current output level (2-pivl,3-day,4-mon,5-ann)

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL iqrst, iwarst, iwgrst, sldrst, snorst

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     section ATEMP has no printout fluxes

   !       section snow is active and producing printout
   IF (SNowfg == 1) CALL snorst(Lev)

   !       section iwater is active and producing printout
   IF (IWatfg == 1) CALL iwarst(Lev)

   !       section solids is active and producing printout
   IF (SLdfg == 1) CALL sldrst(Lev)

   !       section iwtgas is active and producing printout
   IF (IWgfg == 1) CALL iwgrst(Lev)

   !       section iqual is active & producing printout
   IF (IQalfg == 1) CALL iqrst(Lev)

END SUBROUTINE imprst


SUBROUTINE iprint
   USE hspf_scratch_cilge, ONLY: &
         bivl, &
         bunit, &
         datim, &
         edayfg, &
         emonfg, &
         epyrfg, &
         impbfg, &
         imppfg, &
         lsid, &
         lsno, &
         pivl, &
         pivlno, &
         punit
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes, produce printed output and perform
   !     materials balance checks for IMPLND module.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: binu, i1, i2, i3, i4, i5, j, printu, unitfg
   INTEGER, DIMENSION(5) :: exdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL exdate, impacc, impprt, imprst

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
   IF (IMppfg == 2 .OR. IMpbfg == 2) CALL impacc(i1, i2)

   !     always accumulate to the daily level
   CALL impacc(i1, i3)

   IF (EDayfg == 1) THEN
      !       it's the last interval of the day - accumulate daily
      !       fluxes to the month level
      CALL impacc(i3, i4)

      !         it's the last interval of the month - accumulate
      !         monthly fluxes to the year level
      IF (EMonfg == 1) CALL impacc(i4, i5)
   END IF

   !     printout and continuity check
   DO unitfg = 1, 2
      printu = PUnit(unitfg)
      binu = BUnit(unitfg)
      IF (printu/=0 .OR. binu/=0) THEN
         !         printout is required in this set of external units
         !         unitfg= 1 for english, 2 for metric.  printu is the fortran
         !         logical unit no. to be used for printout

         IF ((PIvlno == PIvl .AND. IMppfg == 2) .OR. (PIvlno == BIvl .AND. IMpbfg == 2)) THEN
            !           it's time to handle any pivl level printout, and some
            !           is required
            !           convert hour and minute fields in date/time
            !           to external format
            CALL exdate(DAtim, exdat)
            IF (printu > 0 .AND. IMppfg == 2) THEN
               WRITE(printu, 99001) LSno, LSid, PIvl, exdat

               !     + + + OUTPUT FORMATS + + +
               99001 FORMAT("1", //, " IMPERVIOUS LAND SEGMENT NO. ", i3, 6X, 18X, 5A4, 6X, &
                     &"REPORT FOR ", i4, " INTERVALS ENDING ", i4, "/", i2, "/", i2, i3, ":", i2)
            END IF
            CALL impprt(unitfg, i2, printu, binu)
         END IF

         IF (EDayfg == 1) THEN
            IF (IMppfg <= 3 .OR. IMpbfg <= 3) THEN
               !             it's time to handle daily printout
               IF (printu > 0 .AND. IMppfg <= 3) THEN
                  WRITE(printu, 99002) LSno, LSid, (DAtim(j), j = 1, 3)
                  99002 FORMAT("1", //, " IMPERVIOUS LAND SEGMENT NO. ", i3, 6X, 18X, 5A4, 30X, &
                        &"REPORT FOR DAY ", i4, "/", i2, "/", i2)
               END IF
               CALL impprt(unitfg, i3, printu, binu)
            END IF

            IF (EMonfg == 1) THEN
               IF (IMppfg <= 4 .OR. IMpbfg <= 4) THEN
                  !               it's time to handle monthly printout
                  IF (printu > 0 .AND. IMppfg <= 4) THEN
                     WRITE(printu, 99003) LSno, LSid, (DAtim(j), j = 1, 2)
                     99003 FORMAT("1", //, " IMPERVIOUS LAND SEGMENT NO. ", i3, 6X, 18X, 5A4, 31X, &
                           &"REPORT FOR MONTH ", i4, "/", i2)
                  END IF
                  CALL impprt(unitfg, i4, printu, binu)
               END IF

               IF (EPyrfg == 1) THEN
                  !               it's time to handle yearly printout
                  IF (printu > 0 .AND. IMppfg <= 5) THEN
                     WRITE(printu, 99004) LSno, LSid, (DAtim(j), j = 1, 2)
                     99004 FORMAT("1", //, " IMPERVIOUS LAND SEGMENT NO. ", i3, 6X, 18X, 5A4, 16X, &
                           &"REPORT FOR PRINTOUT YEAR ENDING ", i4, "/", i2)
                  END IF
                  CALL impprt(unitfg, i5, printu, binu)
               END IF
            END IF
         END IF
         !         printout is not required for this set of external units
      END IF
   END DO

   !     reset all flux accumulators and those state variables
   !     used in material balance checks

   !       reset any pivl level variables in use
   IF ((PIvlno == PIvl .AND. IMppfg == 2) .OR. (PIvlno == BIvl .AND. IMpbfg == 2)) CALL imprst(i2)

   IF (EDayfg == 1) THEN
      !       reset any daily variables in use
      CALL imprst(i3)

      IF (EMonfg == 1) THEN
         !         reset any monthly variables in use
         CALL imprst(i4)

         !           reset any yearly variables in use
         IF (EPyrfg == 1) CALL imprst(i5)
      END IF
   END IF

END SUBROUTINE iprint


SUBROUTINE iptot
   USE hspf_scratch_cilge, ONLY: &
         airtfg, &
         iqalfg, &
         iwatfg, &
         iwgfg, &
         sldfg, &
         snowfg
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL airtpt, iqalip, iwatip, iwgsip, sldip, snowpt

   !  + + + PURPOSE + + +
   !     Place the current values of all point-valued output
   !     time series in the INPAD.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION IGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (AIrtfg == 1) CALL airtpt

   IF (SNowfg == 1) CALL snowpt

   IF (IWatfg == 1) CALL iwatip

   IF (SLdfg == 1) CALL sldip

   IF (IWgfg == 1) CALL iwgsip

   IF (IQalfg == 1) CALL iqalip

END SUBROUTINE iptot
