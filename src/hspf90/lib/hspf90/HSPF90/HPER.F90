SUBROUTINE pperln(Ndelt, Sdatim, Ndamon, Emfg, Maxosv, Osvkey)
   USE hspf_crintp_storage, ONLY: &
         file => crinv2_file, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg
   USE hspf_scratch_cplpg, ONLY: &
         agfg, &
         airtfg, &
         messu, &
         msgfl, &
         mstlfg, &
         nitrfg, &
         pestfg, &
         phosfg, &
         pqalfg, &
         pstfg, &
         pwatfg, &
         pwgfg, &
         sedfg, &
         snowfg, &
         tracfg, &
         uunits
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the input for the perlnd module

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
   !     OSVKEY - record on OSV where info for this op will go

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PGEN1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, lev, osvknd, osvkst, osvrec

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL patemp, perrst, pmstla, pnitr, ppest, ppgen, pphos, ppqual, ppstmp, ppwatr, ppwtgs, &
         & psedmt, psnow, ptracr, putosv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (REsmfg == 0) THEN
      !       not resume, initialize the entire osv area
      DO i = 1, Maxosv
         IPad(i) = -999
      END DO
   END IF

   MEssu = FIle(1)
   MSgfl = FIle(15)

   IF (OUtlev > 0) THEN
      !       processing message
      WRITE(MEssu, 99001) OPtno, Ndelt

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", 132("+"), /, " PROCESSING PERVIOUS LAND-SEGMENT NO:", i4, &
            &"     TIME STEP(DELT):", i5, "  MINS")
   END IF

   !     minimum size of osv for this operation
   osvrec = 1
   !     process the general input
   CALL ppgen(Ndelt, Sdatim, Ndamon)
   !       section delimeter
   IF (OUtlev > 1) WRITE(MEssu, 99003)
   !     put english/metric units flag into perlnd common
   UUnits = Emfg

   IF (REsmfg == 1) THEN
      !       read in the rest of the osv from osvfl
      !       - not implemented in this release of hspf
   END IF

   IF (AIrtfg == 1) THEN
      !       input for section atemp
      CALL patemp
      !         section delimeter
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 1)
   END IF

   IF (SNowfg == 1) THEN
      !       input for section snow
      CALL psnow
      !         section delimeter
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      osvrec = max(osvrec, 1)
   END IF

   IF (PWatfg == 1) THEN
      !       input for section pwater
      CALL ppwatr(Sdatim, Ndamon, osvrec)
      !         section delimeter
      IF (OUtlev > 1) WRITE(MEssu, 99003)
   END IF

   IF (SEdfg == 1) THEN
      !       input for section sedmnt
      CALL psedmt
      !         section delimeter
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      !       bigger osv needed
      osvrec = max(osvrec, 3)
   END IF

   IF (PStfg == 1) THEN
      !       input for section pstemp
      CALL ppstmp
      !         section delimeter
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      !       bigger osv needed
      osvrec = max(osvrec, 3)
   END IF

   IF (PWgfg == 1) THEN
      !       input for section pwtgas
      CALL ppwtgs
      !         section delimeter
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      !       bigger osv needed
      osvrec = max(osvrec, 4)
   END IF

   IF (PQalfg == 1) THEN
      !       input for section pqual
      CALL ppqual
      !         section delimeter
      IF (OUtlev > 1) WRITE(MEssu, 99003)
      !       bigger osv needed
      osvrec = max(osvrec, 8)
   END IF

   IF (AGfg == 1) THEN
      !       agricultural chemical sections

      IF (MStlfg == 1) THEN
         !         input for section mstlay
         CALL pmstla
         !           section delimeter
         IF (OUtlev > 1) WRITE(MEssu, 99003)
         !         bigger osv needed
         osvrec = max(osvrec, 8)
      END IF

      IF (PEstfg == 1) THEN
         !         input for section pest
         CALL ppest
         !           section delimeter
         IF (OUtlev > 1) WRITE(MEssu, 99003)
         !         bigger osv needed
         osvrec = max(osvrec, 10)
      END IF

      IF (NItrfg == 1) THEN
         !         input for section nitr
         CALL pnitr
         !           section delimeter
         IF (OUtlev > 1) WRITE(MEssu, 99003)
         !         bigger osv needed
         osvrec = max(osvrec, 14)
      END IF

      IF (PHosfg == 1) THEN
         !         input for section phos
         CALL pphos
         !           section delimeter
         IF (OUtlev > 1) WRITE(MEssu, 99003)
         !         bigger osv needed
         osvrec = max(osvrec, 15)
      END IF

      IF (TRacfg == 1) THEN
         !         input for section tracer
         CALL ptracr
         !           section delimeter
         IF (OUtlev > 1) WRITE(MEssu, 99003)
         !         bigger osv needed
         osvrec = max(osvrec, 16)
      END IF
   END IF

   !     set flux accumulators to zero
   DO lev = 2, 5
      CALL perrst(lev)
   END DO

   !     write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   OPntab(7, OPno) = osvkst
   OPntab(8, OPno) = osvknd
   Osvkey = osvknd

   IF (OUtlev > 0) THEN
      !       done processing message
      WRITE(MEssu, 99002) OPtno
      99002 FORMAT(/, " FINISHED PROCESSING PERVIOUS LAND-SEGMENT NO. ", i4, /, " ", 132("+"))
   END IF
   99003 FORMAT(" ", 132("-"))

END SUBROUTINE pperln


SUBROUTINE ppgen(Ndelt, Sdatim, Ndamon)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         opno => crinv2_opno, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev
   USE hspf_scratch_cplpg, ONLY: &
         agfg, &
         asvec, &
         bflag, &
         bivl, &
         byrend, &
         datim, &
         dayfg, &
         delt, &
         delt5, &
         delt60, &
         hrfg, &
         lsid, &
         lsno, &
         messu, &
         mon, &
         msgfl, &
         nday, &
         ndays, &
         nxtmon, &
         perbfg, &
         perpfg, &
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
   !     Process the general input for the PERLND module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDELT  - simulation time interval in minutes
   !     SDATIM - starting date/time
   !     NDAMON - no. of days in each month of calendar year

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PGEN1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i0, i1, i1440, j, jlkxxx, l, last, nval, pdelt, sclu, sgrp, tbno, tbsb
   INTEGER, DIMENSION(14) :: ival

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
   i1440 = 1440
   !     error/warn message cluster
   sclu = 300

   IF (OUtlev > 1) THEN
      !       processing message
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PROCESSING GENERAL INPUT")
   END IF

   !     incorporate information obtained from global and opn sequence blks
   LSno = OPtno

   DElt = Ndelt
   DElt60 = DElt / 60.0
   DElt5 = DElt / 5.0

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
   tbno = 1
   tbsb = 1
   nval = 12
   CALL itable(tbno, tbsb, nval, i1, ASvec)

   !     find the highest numbered active section
   last = 0
   DO l = 1, 12
      !         new highest
      IF (ASvec(l) == 1) last = l
   END DO

   IF (last == 0) THEN
      !       error - there are no active sections
      CALL omsti(LSno)
      sgrp = 1
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   !     determine whether any agricultural chemical section is active
   AGfg = 0
   DO i = 8, 12
      !         ag sections on
      IF (ASvec(i) == 1) AGfg = 1
   END DO

   !     process print - info
   tbno = 2
   tbsb = 1
   nval = 14
   CALL itable(tbno, tbsb, nval, i1, ival)

   DO i = 1, 12
      PFlag(i) = ival(i)
   END DO
   PIvl = ival(13)
   PYrend = ival(14)

   !     set printout levels for active sections to 6 and find min level
   PErpfg = 6
   DO i = 1, 12
      !         inactive
      IF (ASvec(i) == 0) PFlag(i) = 6
      jlkxxx = PFlag(i)
      PErpfg = min0(PErpfg, jlkxxx)
   END DO

   IF (PErpfg == 2) THEN
      !       check pivl for validity
      pdelt = PIvl * Ndelt
      IF (mod(i1440, pdelt)/=0) THEN
         !         error - printout frequency, as implied by
         !         pivl, must be an integer fraction of a day
         CALL omsti(OPtno)
         CALL omsti(pdelt)
         sgrp = 2
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   !     process binary - info
   tbno = 3
   tbsb = 1
   nval = 14
   CALL itable(tbno, tbsb, nval, i1, ival)
   DO i = 1, 12
      BFlag(i) = ival(i)
   END DO
   BIvl = ival(13)
   BYrend = ival(14)

   !     set bin out levels for active sections to 6 and find min level
   PErbfg = 6
   DO i = 1, 12
      !         inactive
      IF (ASvec(i) == 0) BFlag(i) = 6
      jlkxxx = BFlag(i)
      PErbfg = min0(PErbfg, jlkxxx)
   END DO

   IF (PErbfg == 2) THEN
      !       check bivl for validity
      pdelt = BIvl * Ndelt
      IF (mod(i1440, pdelt)/=0) THEN
         !         error - printout frequency, as implied by
         !         bivl, must be an integer fraction of a day
         CALL omsti(OPtno)
         CALL omsti(pdelt)
         sgrp = 3
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   !     process table - type gen-info
   tbno = 4
   tbsb = 1
   nval = 11
   CALL itable(tbno, tbsb, nval, i1, ival)

   DO j = 1, 5
      LSid(j) = ival(j)
   END DO

   DO j = 1, 6
      UNit(j + 1) = ival(5 + j)
   END DO

   !     check output files - if not open, open them with standard name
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
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   IF (OUtlev > 1) THEN
      !       finished processing message
      WRITE(MEssu, 99002)
      99002 FORMAT(/, " FINISHED PROCESSING GENERAL INPUT")
   END IF

END SUBROUTINE ppgen


SUBROUTINE perlnd(Stivl, Width)
   USE hspf_scratch_cplpg, ONLY: &
         agfg, &
         airtfg, &
         datim, &
         dayfg, &
         delt, &
         edayfg, &
         emonfg, &
         epyrfg, &
         hrfg, &
         ivl, &
         ivl1, &
         lsno, &
         messu, &
         msgfl, &
         mstlfg, &
         nday, &
         ndays, &
         nitrfg, &
         nxtmon, &
         perbfg, &
         perpfg, &
         pestfg, &
         phosfg, &
         pivl, &
         pivlno, &
         pqalfg, &
         pstfg, &
         pwatfg, &
         pwgfg, &
         pyrend, &
         sedfg, &
         snowfg, &
         spafp, &
         spaknd, &
         spivl, &
         spnund, &
         spopno, &
         spout, &
         stfg, &
         tracfg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Simulate hydrological and/or water quality processes for a
   !     pervious land-segment for one ISPAN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - of inpad
   !     WIDTH  - inpad width

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PGEN2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: idelt, ilev

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA optyp/"PERLND"/

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, atemp, mstlay, nitr, pbarot, pest, phos, pprint, pptot, pqrst, pqual, pstemp, &
         & pwater, pwtgas, sedmnt, snow, specl, tracer, upquan

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IVl = Stivl - 1
   IVl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))

   !       put initial values of point-valued time series into INPAD
   IF (Stivl == 1) CALL pptot

   !     time loop
   DO IVl = Stivl, Width + Stivl - 1
      IVl1 = IVl + 1
      SPivl = SPivl + 1
      !       increment time and set time-related flags
      CALL addtim(idelt, NDay, PIvl, PYrend, DAtim, PIvlno, NDays, NXtmon, HRfg, DAyfg, EDayfg, &
            & EMonfg, EPyrfg)

      !       hour and day flags are always set on in first interval,to
      !       force calculation of intermittently computed values
      IF (STfg == 1) THEN
         !         first interval of run
         HRfg = 1
         DAyfg = 1
      END IF

      IF (PQalfg == 1) THEN
         !         reset fluxes for pqual -- needs to happen before specacts -- jlk
         ilev = 1
         CALL pqrst(ilev)
      END IF

      !         special actions are being taken and there is at least one left
      IF (SPafp > 0 .AND. SPafp <= SPaknd) CALL specl(optyp, LSno, SPaknd, SPopno, DAtim, MEssu, &
            & MSgfl, SPivl, SPout, SPnund, SPafp)

      !       perform the simulation
      IF (AIrtfg == 1) CALL atemp(optyp)

      IF (SNowfg == 1) CALL snow(optyp)

      IF (PWatfg == 1) CALL pwater

      IF (SEdfg == 1) CALL sedmnt

      IF (PStfg == 1) CALL pstemp

      IF (PWgfg == 1) CALL pwtgas

      IF (PQalfg == 1) CALL pqual

      IF (AGfg == 1) THEN
         !         code to call agricultural sections
         IF (MStlfg == 1) CALL mstlay

         IF (PEstfg == 1) CALL pest

         IF (NItrfg == 1) CALL nitr

         IF (PHosfg == 1) CALL phos

         IF (TRacfg == 1) CALL tracer
      END IF

      !       output time series
      CALL pptot
      CALL pbarot

      !       handle flux accumulation, printout
      IF ((PErpfg < 6) .OR. (PErbfg < 6)) CALL pprint
      !       not at start of run anymore
      STfg = 0

      !       update pipes for user-defined variable quantities
      CALL upquan(SPivl, SPopno)

      !       end time loop
   END DO

END SUBROUTINE perlnd


SUBROUTINE pbarot
   USE hspf_scratch_cplpg, ONLY: &
         agfg, &
         nitrfg, &
         pestfg, &
         phosfg, &
         pqalfg, &
         pwatfg, &
         pwgfg, &
         sedfg, &
         snowfg, &
         tracfg
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL nitrpb, pestpb, phospb, pqalpb, pwatpb, pwgspb, sedtpb, snowpb, tracpb

   !  + + + PURPOSE + + +
   !     Place the current values of all bar-valued output
   !     time series in the INPAD.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (SNowfg == 1) CALL snowpb

   IF (PWatfg == 1) CALL pwatpb

   IF (SEdfg == 1) CALL sedtpb

   IF (PWgfg == 1) CALL pwgspb

   IF (PQalfg == 1) CALL pqalpb

   IF (AGfg == 1) THEN
      !       one or more of the agri-chemical sections are on
      IF (PEstfg == 1) CALL pestpb

      IF (NItrfg == 1) CALL nitrpb

      IF (PHosfg == 1) CALL phospb

      IF (TRacfg == 1) CALL tracpb
   END IF

END SUBROUTINE pbarot


SUBROUTINE peracc(Frmrow, Torow)
   USE hspf_scratch_cplpg, ONLY: &
         agfg, &
         nitrfg, &
         pestfg, &
         phosfg, &
         pqalfg, &
         pwatfg, &
         pwgfg, &
         sedfg, &
         snowfg, &
         tracfg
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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL nitacc, phoacc, pqacc, pstacc, pwaacc, pwgacc, sdacc, snoacc, tracc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     section ATEMP has no output fluxes

   !       section snow is active
   IF (SNowfg == 1) CALL snoacc(Frmrow, Torow)

   !       section pwater is active
   IF (PWatfg == 1) CALL pwaacc(Frmrow, Torow)

   !       section sedmnt is active
   IF (SEdfg == 1) CALL sdacc(Frmrow, Torow)

   !     section PSTEMP has no output fluxes

   !       section pwtgas is active
   IF (PWgfg == 1) CALL pwgacc(Frmrow, Torow)

   !       section pqual is active
   IF (PQalfg == 1) CALL pqacc(Frmrow, Torow)

   IF (AGfg == 1) THEN
      !       section mstlay has no output fluxes

      !         section pest is active
      IF (PEstfg == 1) CALL pstacc(Frmrow, Torow)

      !         section nitr is active
      IF (NItrfg == 1) CALL nitacc(Frmrow, Torow)

      !         section phos is active
      IF (PHosfg == 1) CALL phoacc(Frmrow, Torow)

      !         section tracer is active
      IF (TRacfg == 1) CALL tracc(Frmrow, Torow)
   END IF

END SUBROUTINE peracc


SUBROUTINE perprt(Unitfg, Lev, Printu, Binu)
   USE hspf_scratch_cplpg, ONLY: &
         agfg, &
         airtfg, &
         bflag, &
         mstlfg, &
         nitrfg, &
         pestfg, &
         pflag, &
         phosfg, &
         pqalfg, &
         pstfg, &
         pwatfg, &
         pwgfg, &
         sedfg, &
         snowfg, &
         tracfg, &
         uunits
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform printout and continuity checks for module PERLND.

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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PGEN2 + + +

   !  + + + SAVES + + +
   CHARACTER(8), DIMENSION(2), SAVE :: agunit

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(8) :: agmaid
   INTEGER :: lbinu, lprtu, operfg
   REAL :: mfacta, mfactb

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA agunit/"(LB/AC) ", "(KG/HA) "/

   !  + + + EXTERNALS + + +
   EXTERNAL airprt, mstprt, nitprt, pesprt, phoprt, pqprt, ptprt, pwaprt, pwgprt, sdprt, snoprt, &
         & traprt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   operfg = 1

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

   IF (PWatfg == 1) THEN
      !       section pwater is active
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
      !         section pwater produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL pwaprt(Unitfg, Lev, lprtu, lbinu)
   END IF

   IF (SEdfg == 1) THEN
      !       section sedmnt is active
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
      !         section sedmnt produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL sdprt(Unitfg, Lev, lprtu, lbinu)
   END IF

   IF (PStfg == 1) THEN
      !       section pstemp is active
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
      !         section pstemp produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL ptprt(Unitfg, Lev, lprtu, lbinu)
   END IF

   IF (PWgfg == 1) THEN
      !       section pwtgas is active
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
      !         section pwtgas produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL pwgprt(Unitfg, Lev, lprtu, lbinu)
   END IF

   IF (PQalfg == 1) THEN
      !       section pqual is active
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
      !         section pqual produces printout at this level
      IF (lprtu > 0 .OR. lbinu > 0) CALL pqprt(Unitfg, Lev, lprtu, lbinu)
   END IF

   IF (AGfg == 1) THEN
      !       mass per area conversion factors
      IF (UUnits == 1) THEN
         IF (Unitfg == 1) THEN
            !           english to english
            mfacta = 1.0
         ELSE
            !           english to metric
            mfacta = 1.122
         END IF
      ELSE IF (Unitfg == 1) THEN
         !           metric to english
         mfacta = 0.8913
      ELSE
         !           metric to metric
         mfacta = 1.0
      END IF

      mfactb = 0.0

      !       get correct values for identifying printout units
      IF (Unitfg == 1) THEN
         agmaid = agunit(1)
      ELSE
         agmaid = agunit(2)
      END IF

      IF (MStlfg == 1) THEN
         !         section mstlay is active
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
         !           section mstlay produces printout at this level
         IF (lprtu > 0 .OR. lbinu > 0) CALL mstprt(Lev, lprtu, agmaid, mfacta, mfactb, Unitfg, &
               & lbinu)
      END IF

      IF (PEstfg == 1) THEN
         !         section pest is active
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
         !           section pest produces printout at this level
         IF (lprtu > 0 .OR. lbinu > 0) CALL pesprt(Lev, lprtu, agmaid, mfacta, mfactb, Unitfg, &
               & lbinu)
      END IF

      IF (NItrfg == 1) THEN
         !         section nitr is active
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
         !           section nitr produces printout at this level
         IF (lprtu > 0 .OR. lbinu > 0) CALL nitprt(Lev, lprtu, agmaid, mfacta, mfactb, Unitfg, &
               & lbinu)
      END IF

      IF (PHosfg == 1) THEN
         !         section phos is active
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
         !           section phos produces printout at this level
         IF (lprtu > 0 .OR. lbinu > 0) CALL phoprt(Lev, lprtu, agmaid, mfacta, mfactb, Unitfg, &
               & lbinu)
      END IF

      IF (TRacfg == 1) THEN
         !         section tracer is active
         IF (Printu > 0 .AND. PFlag(12) <= Lev) THEN
            lprtu = Printu
         ELSE
            lprtu = 0
         END IF
         IF (Binu > 0 .AND. abs(BFlag(12)) <= Lev) THEN
            lbinu = Binu
         ELSE
            lbinu = 0
         END IF
         !           section tracer produces printout at this level
         IF (lprtu > 0 .OR. lbinu > 0) CALL traprt(Lev, lprtu, agmaid, mfacta, mfactb, Unitfg, &
               & lbinu)
      END IF
   END IF

END SUBROUTINE perprt


SUBROUTINE perrst(Lev)
   USE hspf_scratch_cplpg, ONLY: &
         agfg, &
         nitrfg, &
         pestfg, &
         phosfg, &
         pqalfg, &
         pwatfg, &
         pwgfg, &
         sedfg, &
         snowfg, &
         tracfg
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
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL nitrst, phorst, pqrst, pstrst, pwarst, pwgrst, sdrst, snorst, trrst

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     section ATEMP has no output fluxes

   !       section snow is active
   IF (SNowfg == 1) CALL snorst(Lev)

   !       section pwater is active
   IF (PWatfg == 1) CALL pwarst(Lev)

   !       section sedmnt is active
   IF (SEdfg == 1) CALL sdrst(Lev)

   !     section PSTEMP has no output fluxes

   !       section pwtgas is active
   IF (PWgfg == 1) CALL pwgrst(Lev)

   !       section pqual is active
   IF (PQalfg == 1) CALL pqrst(Lev)

   IF (AGfg == 1) THEN
      !       section mstlay has no output fluxes

      !         section pest is active
      IF (PEstfg == 1) CALL pstrst(Lev)

      !         section nitr is active
      IF (NItrfg == 1) CALL nitrst(Lev)

      !         section phos is active
      IF (PHosfg == 1) CALL phorst(Lev)

      !         section tracer is active
      IF (TRacfg == 1) CALL trrst(Lev)
   END IF

END SUBROUTINE perrst


SUBROUTINE pprint
   USE hspf_scratch_cplpg, ONLY: &
         bivl, &
         bunit, &
         datim, &
         edayfg, &
         emonfg, &
         epyrfg, &
         lsid, &
         lsno, &
         perbfg, &
         perpfg, &
         pivl, &
         pivlno, &
         punit
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Accumulate fluxes, produce printed output and perform
   !     materials balance checks for PERLND module.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PGEN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: binu, i1, i2, i3, i4, i5, j, printu, unitfg
   INTEGER, DIMENSION(5) :: exdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL exdate, peracc, perprt, perrst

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
   IF (PErpfg == 2 .OR. PErbfg == 2) CALL peracc(i1, i2)

   !     always accumulate to the daily level
   CALL peracc(i1, i3)

   IF (EDayfg == 1) THEN
      !       it's the last interval of the day - accumulate daily
      !       fluxes to the month level
      CALL peracc(i3, i4)

      !         it's the last interval of the month - accumulate
      !         monthly fluxes to the year level
      IF (EMonfg == 1) CALL peracc(i4, i5)
   END IF

   !     printout and continuity check
   DO unitfg = 1, 2
      printu = PUnit(unitfg)
      binu = BUnit(unitfg)
      IF (printu/=0 .OR. binu/=0) THEN
         !         printout is required in this set of external units.
         !         unitfg= 1 for english, 2 for metric.  printu is the
         !         fortran logical unit no. to be used for printout.

         IF ((PIvlno == PIvl .AND. PErpfg == 2) .OR. (PIvlno == BIvl .AND. PErbfg == 2)) THEN
            !           it's time to handle any pivl level printout, and some is required
            !           transform hour and minute fields in date/time to external format
            CALL exdate(DAtim, exdat)
            IF (printu > 0 .AND. PErpfg == 2) THEN
               WRITE(printu, 99001) LSno, LSid, PIvl, exdat

               !     + + + OUTPUT FORMATS + + +
               99001 FORMAT("1", //, " PERVIOUS LAND SEGMENT NO. ", i3, 6X, 20X, 5A4, 6X, &
                     & "REPORT FOR ", i4, " INTERVALS ENDING ", i4, "/", i2, "/", i2, i3, ":", i2)
            END IF
            CALL perprt(unitfg, i2, printu, binu)
         END IF

         IF (EDayfg == 1) THEN
            IF (PErpfg <= 3 .OR. PErbfg <= 3) THEN
               !             it's time to handle daily printout
               IF (printu > 0 .AND. PErpfg <= 3) THEN
                  WRITE(printu, 99002) LSno, LSid, (DAtim(j), j = 1, 3)
                  99002 FORMAT("1", //, " PERVIOUS LAND SEGMENT NO. ", i3, 6X, 20X, 5A4, 30X, &
                        &"REPORT FOR DAY ", i4, "/", i2, "/", i2)
               END IF
               CALL perprt(unitfg, i3, printu, binu)
            END IF

            IF (EMonfg == 1) THEN
               IF (PErpfg <= 4 .OR. PErbfg <= 4) THEN
                  !               it's time to handle monthly printout
                  IF (printu > 0 .AND. PErpfg <= 4) THEN
                     WRITE(printu, 99003) LSno, LSid, (DAtim(j), j = 1, 2)
                     99003 FORMAT("1", //, " PERVIOUS LAND SEGMENT NO. ", i3, 6X, 20X, 5A4, 31X, &
                           &"REPORT FOR MONTH ", i4, "/", i2)
                  END IF
                  CALL perprt(unitfg, i4, printu, binu)
               END IF

               IF (EPyrfg == 1) THEN
                  !               it's time to handle yearly printout
                  IF (printu > 0 .AND. PErpfg <= 5) THEN
                     WRITE(printu, 99004) LSno, LSid, (DAtim(j), j = 1, 2)
                     99004 FORMAT("1", //, " PERVIOUS LAND SEGMENT NO. ", i3, 6X, 20X, 5A4, 16X, &
                           &"REPORT FOR PRINTOUT YEAR ENDING ", i4, "/", i2)
                  END IF
                  CALL perprt(unitfg, i5, printu, binu)
               END IF
            END IF
         END IF
         !         printout is not required for this set of external units
      END IF
   END DO

   !     reset all flux accumulators and those state variables
   !     used in material balance checks
   !       reset any pivl level variables in use
   IF ((PIvlno == PIvl .AND. PErpfg == 2) .OR. (PIvlno == BIvl .AND. PErbfg == 2)) CALL perrst(i2)

   IF (EDayfg == 1) THEN
      !       reset any daily variables in use
      CALL perrst(i3)

      IF (EMonfg == 1) THEN
         !         reset any monthly variables in use
         CALL perrst(i4)

         !           reset any yearly variables in use
         IF (EPyrfg == 1) CALL perrst(i5)
      END IF
   END IF

END SUBROUTINE pprint


SUBROUTINE pptot
   USE hspf_scratch_cplpg, ONLY: &
         agfg, &
         airtfg, &
         mstlfg, &
         nitrfg, &
         pestfg, &
         phosfg, &
         pqalfg, &
         pstfg, &
         pwatfg, &
         pwgfg, &
         sedfg, &
         snowfg, &
         tracfg
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL airtpt, mstlpt, nitrpt, pestpt, phospt, pqalpt, pstpt, pwatpt, pwgspt, sedtpt, snowpt, &
         & tracpt

   !  + + + PURPOSE + + +
   !     Place the current values of all point-valued output
   !     time series in the INPAD.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PGEN2 + + +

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

   IF (PWatfg == 1) CALL pwatpt

   IF (SEdfg == 1) CALL sedtpt

   IF (PStfg == 1) CALL pstpt

   IF (PWgfg == 1) CALL pwgspt

   IF (PQalfg == 1) CALL pqalpt

   IF (AGfg == 1) THEN
      !       one or more of the agri-chemical sections are on
      IF (MStlfg == 1) CALL mstlpt

      IF (PEstfg == 1) CALL pestpt

      IF (NItrfg == 1) CALL nitrpt

      IF (PHosfg == 1) CALL phospt

      IF (TRacfg == 1) CALL tracpt
   END IF

END SUBROUTINE pptot
