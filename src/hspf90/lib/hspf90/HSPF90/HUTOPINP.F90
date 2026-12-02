SUBROUTINE pcopy(Ndelt, Sdatim, Ndamon, Emfg, Maxosv, Osvkey)
   USE hspf_crintp_storage, ONLY: &
         file => crinv2_file, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg
   USE hspf_scratch_ccopy, ONLY: copyno, &
         datim, &
         delt, &
         messu, &
         mnval, &
         mon, &
         nday, &
         ndays, &
         numbr, &
         ptval, &
         spivl, &
         spopno, &
         uunits, &
         yr
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Process the input for the copy module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(INOUT) :: Osvkey

   !  + + + ARGUMENT DEFINITIONS + + +
   ! NDELT  - simulation time interval in minutes
   ! SDATIM - starting date/time
   ! NDAMON - no. of days in each month of calendar year
   ! EMFG   - english/metric units flag (english-1,metric-2)
   ! MAXOSV - maximum size of osv
   ! OSVKEY - last osv file record written

   !  + + + COMMON BLOCKS + + +
   ! + + + COMMON BLOCKS- SCRTCH, VERSION COPY1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i2, osvknd, osvkst, osvrec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, putosv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i2 = 2
   MEssu = FIle(1)

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99001) OPtno

      ! + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", 132("+"), /, " ", "PROCESSING COPY OPERATION NO. ", i4)
   END IF

   IF (REsmfg/=1) THEN
      ! read the general part of the osv from osvfl
      ! - not implemented in this release of hspf
      ! initialize the entire osv
      DO i = 1, Maxosv
         IPad(i) = -999
      END DO

      ! place information into osv
      COpyno = OPtno
      MEssu = FIle(1)
      DElt = Ndelt
      DO i = 1, 12
         NDay(i) = Ndamon(i)
      END DO
      DO i = 1, 5
         DAtim(i) = Sdatim(i)
      END DO
      ! following value is assigned so that subroutine addtim will
      ! work ok
      NDays = daymnh(YR, MOn, NDay)
      SPivl = 0
      SPopno = OPno
      UUnits = Emfg

      ! initialize current values
      DO i = 1, 20
         PTval(i) = -1.0E30
         MNval(i) = -1.0E30
      END DO
   END IF

   ! get no. of time series to be copied -- table-type timeseries
   CALL itable(i1, i1, i2, i1, NUmbr)

   osvrec = 1

   ! write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   OPntab(7, OPno) = osvkst
   OPntab(8, OPno) = osvknd
   Osvkey = osvknd

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99002) OPtno
      99002 FORMAT(/, " FINISHED PROCESSING COPY OPERATION NO. ", i4, /, " ", 132("+"))
   END IF

END SUBROUTINE pcopy


SUBROUTINE pdispl(Ndelt, Sdatim, Ndamon, Emfg, Maxosv, Osvkey)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         file => crinv2_file, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg
   USE hspf_scratch_cdisp, ONLY: blankr, &
         daspan, &
         data, &
         datim, &
         delt, &
         digit1, &
         digit2, &
         dispno, &
         dyval, &
         file1, &
         file2, &
         fmt1, &
         fmt2, &
         fmt3, &
         fmt4, &
         fmt5, &
         hrspan, &
         info1, &
         info2, &
         ivlday, &
         messu, &
         mnspan, &
         months, &
         msgfl, &
         nday, &
         nivl, &
         pdelt, &
         pivl, &
         pivlno, &
         pshfg, &
         pyrend, &
         pyrfg, &
         stval, &
         tran, &
         trncod, &
         uunits
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Process the input for the disply module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(INOUT) :: Osvkey

   !  + + + ARGUMENT DEFINITIONS + + +
   ! NDELT  - simulation time interval in minutes
   ! SDATIM - starting date/time
   ! NDAMON - no. of days in each month of calendar year
   ! EMFG   - english/metric units flag (english-1,metric-2)
   ! MAXOSV - maximum size of osv
   ! OSVKEY - last osv file record written

   !  + + + COMMON BLOCKS + + +
   ! + + + COMMON BLOCKS- SCRTCH, VERSION DISPLY1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: blnk1, clen, col, cont, fore, i, i1, i1440, i15, i2, i4, i6, initfg, j, k, mo, nb4, &
         & nd, nd28, nd4, osvknd, osvkst, osvrec, sclu, sgrp, subb, y, zeroc
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER, DIMENSION(16) :: fmt11
   INTEGER, DIMENSION(2) :: fora, forf
   INTEGER, DIMENSION(3) :: fors, fort
   CHARACTER(1), DIMENSION(24) :: kwdlb1
   CHARACTER(4), DIMENSION(6) :: kwdlib
   INTEGER, DIMENSION(2, 12) :: montht

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1), (kwdlib, kwdlb1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hsckfl, itable, omsg, omstc, omsti, putosv, rtable, setvec, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 371

   IF (REsmfg/=1) THEN
      ! read the osv from osvfl - not implemented in this release
      ! of hspf
      ! initialize the entire osv area
      DO i = 1, Maxosv
         IPad(i) = -999
      END DO
   END IF

   MEssu = FIle(1)
   MSgfl = FIle(15)
   i1 = 1
   i2 = 2
   i4 = 4
   i6 = 6
   i15 = 15
   i1440 = 1440

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99008) OPtno, Ndelt

      ! + + + OUTPUT FORMATS + + +
      99008 FORMAT(/, " ", 132("+"), /, " PROCESSING DISPLY OPERATION NO.", i5, &
            "  TIME INTERVAL", i5, &
            &" MINS")
   END IF

   ! get keyword and other strings
   sgrp = 1
   initfg = 1
   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)

   READ(chstr, 99001) kwdlib, blnk1, zeroc

   ! + + + INPUT FORMATS + + +
   99001 FORMAT(6(a4, 1X), 2A1)

   ! incorporate information obtained from global and opn seq blocks
   DIspno = OPtno
   DElt = Ndelt
   DO i = 1, 5
      DAtim(i) = Sdatim(i)
   END DO
   DO i = 1, 12
      NDay(i) = Ndamon(i)
   END DO

   PIvlno = 0
   UUnits = Emfg

   ! process table-type disply-info1
   CALL itable(i1, i1, i15, i1, INfo1)

   IF (DIgit1 == blnk1) DIgit1 = zeroc

   IF (DIgit2 == blnk1) DIgit2 = zeroc

   ! check output files - if not open, then open with standard name
   IF (FIle1 > 0) CALL hsckfl(FIle1)

   IF (FIle2 > 0) CALL hsckfl(FIle2)

   ! check for valid keywords
   WRITE(chstr(1:4), 99010) TRan(1)
   TRncod = chkstr(i4, i6, chstr1, kwdlb1)

   IF (TRncod == 0) THEN
      ! invalid keyword
      WRITE(chstr(1:4), 99010) TRan(1)
      CALL omstc(i4, chstr1)
      sgrp = 2
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      ! check for default
   ELSE IF (TRncod == 6) THEN
      TRncod = 1
      READ(kwdlib(1), 99007) TRan(1)
      99007 FORMAT(a4)
   END IF

   ! determine the initial value to go into arrays/accumulators
   ! casentry trncod
   SELECT CASE (TRncod)
   CASE (1)
   CASE (2)
   CASE (3)
      ! case 3                 max
      STval = -1.0E30
      GOTO 100
   CASE (4)
      ! case 4                 min
      STval = +1.0E30
      GOTO 100
   CASE (5)
   END SELECT

   ! case 1, 2, and 5       sum, aver, and last
   STval = 0.0
   ! endcase

   ! read formatting data from msgfl
   100 sgrp = 3
   initfg = 1
   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99002) FMt1

   initfg = 0
   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99002) fmt11

   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99003)((montht(i, j), i = 1, 2), j = 1, 6)

   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99003)((montht(i, j), i = 1, 2), j = 7, 12)

   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99004) fors, forf, fora, fore, BLankr
   99004 FORMAT(9A4)

   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99005) fort
   99005 FORMAT(3A4)

   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99006) HRspan, DAspan, MNspan
   99006 FORMAT(3(a4, a2))

   IF (PIvl > 0) THEN
      ! short-span summary is to be printed
      PDelt = PIvl * Ndelt
      IF (mod(i1440, PDelt)/=0) THEN
         ! error - data interval, as implied by pivl, must be an
         ! integer fraction of a day
         CALL omsti(OPtno)
         CALL omsti(PDelt)
         sgrp = 4
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF

      ! determine the particulars of this display
      IF (PDelt < 60) THEN
         ! use alternate format, so hours go from 0: through 23:
         DO i = 1, 16
            FMt1(i) = fmt11(i)
         END DO
         PShfg = 1
         NIvl = 60 / PDelt
      ELSE
         PShfg = 2
         NIvl = 1440 / PDelt
      END IF

      ! put the user's specification of the number of decimal digits
      ! into these format building blocks

      FMt1(5) = DIgit1
      FMt1(9) = DIgit1
      FMt1(15) = DIgit1

      ! initialize the data array
      DO i = 1, 31
         DO j = 1, 60
            DAta(j, i) = STval
         END DO
      END DO
   ELSE
      ! no short span display
      PShfg = 0
   END IF

   IF (PYrfg == 1) THEN
      ! annual summary is required - initialize data array and
      ! build printout formats
      forf(2) = DIgit2
      DO i = 1, 3
         FMt2(i) = fors(i)
         FMt3(i) = fors(i)
         FMt4(i) = fors(i)
         FMt5(i) = fort(i)
      END DO

      DO col = 1, 12
         k = col + PYrend
         IF (k <= 12) THEN
            mo = k
         ELSE
            mo = k - 12
         END IF
         ! subscript base for format array
         subb = (2 * col) + 2
         ! build heading
         DO i = 1, 2
            MOnths(i, col) = montht(i, mo)
         END DO
         ! build formats
         DO i = 1, 2
            FMt2(subb + i - 1) = forf(i)
            FMt5(subb + i - 1) = forf(i)
         END DO
         ! find no. of days in a leap year
         y = 1976
         nd = daymnh(y, mo, Ndamon)

         ! casentry (nd-28)
         nd28 = nd - 28
         IF (nd28 == 1) THEN
            ! feb
            DO i = 1, 2
               FMt3(subb + i - 1) = fora(i)
               FMt4(subb + i - 1) = fora(i)
            END DO
         ELSE IF (nd28 == 2) THEN
            ! apr,jun,sep,nov
            DO i = 1, 2
               FMt3(subb + i - 1) = forf(i)
               FMt4(subb + i - 1) = fora(i)
            END DO
         ELSE IF (nd28 == 3) THEN
            ! jan,mar,may,jul,aug,oct,dec
            DO i = 1, 2
               FMt3(subb + i - 1) = forf(i)
               FMt4(subb + i - 1) = forf(i)
            END DO
         END IF

         ! initialize data array
         nd4 = nd
         CALL setvec(nd4, STval, DYval(1, col))
         ! blanks
         nb4 = 31 - nd4
         IF (nb4 > 0) CALL setvec(nb4, BLankr, DYval((nd + 1), col))
      END DO

      ! finish the formats
      FMt2(28) = fore
      FMt3(28) = fore
      FMt4(28) = fore
      FMt5(28) = fore
      ! find no. of intervals in a day
      IVlday = 1440 / Ndelt
   END IF

   ! process table-type disply-info2
   CALL rtable(i2, i1, i4, i1, INfo2)

   ! no. of records (1000 2-byte words long) for osv
   osvrec = 5
   ! write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   OPntab(7, OPno) = osvkst
   OPntab(8, OPno) = osvknd
   Osvkey = osvknd

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99009) OPtno
      99009 FORMAT(/, " FINISHED PROCESSING DISPLAY OPERATION NO.", i5, /, " ", 132("+"))
   END IF
   99002 FORMAT(16A4)
   99003 FORMAT(12A4)
   99010 FORMAT(a4)

END SUBROUTINE pdispl


SUBROUTINE pgener(Ndelt, Sdatim, Ndamon, Emfg, Maxosv, Osvkey)
   USE hspf_crintp_storage, ONLY: &
         file => crinv2_file, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev
   USE hspf_scratch_cgene, ONLY: datim, &
         delt, &
         genrno, &
         k, &
         messu, &
         mon, &
         msgfl, &
         nday, &
         ndays, &
         nterms, &
         nts, &
         opcode, &
         spivl, &
         spopno, &
         sum, &
         uunits, &
         yr
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Process the input for the gener module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(INOUT) :: Osvkey

   !  + + + ARGUMENT DEFINITIONS + + +
   ! NDELT  - simulation time interval in minutes
   ! SDATIM - starting date/time
   ! NDAMON - no. of days in each month of calendar year
   ! EMFG   - english/metric units flag (english-1,metric-2)
   ! MAXOSV - maximum size of osv
   ! OSVKEY - last osv file record written

   !  + + + COMMON BLOCKS + + +
   ! + + + COMMON BLOCKS- SCRTCH, VERSION GENER1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i2, i3, i4, osvknd, osvkst, osvrec
   INTEGER, DIMENSION(2) :: ival

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL itable, putosv, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! initialize the entire osv
   DO i = 1, Maxosv
      IPad(i) = -999
   END DO

   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   MEssu = FIle(1)

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99001) OPtno, Ndelt

      ! + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", 132("+"), /, " PROCESSING INPUT FOR TRANSGENERATION OPERATION NO.", i5, &
            &"  TIME INTERVAL=", i5, " MINS")
   END IF

   ! place information into osv
   GEnrno = OPtno
   MEssu = FIle(1)
   MSgfl = FIle(15)
   DElt = Ndelt
   DO i = 1, 12
      NDay(i) = Ndamon(i)
   END DO
   DO i = 1, 5
      DAtim(i) = Sdatim(i)
   END DO
   ! following value is assigned so that subroutine addtim will
   ! work ok
   NDays = daymnh(YR, MOn, NDay)
   SPivl = 0
   SPopno = OPno
   UUnits = Emfg

   DO i = 1, 20
      SUm(i) = 0.0
   END DO

   ! get the operation code - table-type opcode
   CALL itable(i1, i1, i2, i1, ival)
   OPcode = ival(1)
   NTs = ival(2)
   IF (OPcode == 8) THEN
      ! operation is power series - get number of terms
      CALL itable(i2, i1, i1, i1, ival)
      NTerms = ival(1)
      ! get coefficients
      CALL rtable(i3, i1, NTerms, i1, K)
   END IF
   IF ((OPcode >= 9) .AND. (OPcode <= 11)) THEN
      ! constant needed
      i = 1
   ELSE IF ((OPcode >= 24) .AND. (OPcode <= 26)) THEN
      ! constant needed
      i = 1
   ELSE
      ! no constant needed
      i = 0
   END IF

   ! get constant
   IF (i == 1) CALL rtable(i4, i1, i1, i1, K)

   osvrec = 1
   ! write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   OPntab(7, OPno) = osvkst
   OPntab(8, OPno) = osvknd
   Osvkey = osvknd

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99002) OPtno
      99002 FORMAT(/, " FINISHED PROCESSING TRANSGENERATION OPERATION NO.", i5, /, " ", 132("+"))
   END IF

END SUBROUTINE pgener


SUBROUTINE pmutsn(Ndelt, Sdatim, Ndamon, Emfg, Maxosv, Osvkey)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         file => crinv2_file, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg
   USE hspf_scratch_cmuts, ONLY: datim, &
         delt, &
         filval, &
         messu, &
         missfg, &
         mon, &
         msgfl, &
         mutfl, &
         mutinf, &
         mutno, &
         ncurv, &
         nday, &
         ndays, &
         nmn, &
         npt, &
         pivl, &
         pivlno, &
         stfg, &
         uunits, &
         yr
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! process the input for the mutsin module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(INOUT) :: Osvkey

   !  + + + ARGUMENT DEFINITIONS + + +
   ! NDELT  - simulation time interval in minutes
   ! SDATIM - starting date/time
   ! NDAMON - no. of days in each month of calendar year
   ! EMFG   - english/metric units flag (english-1,metric-2)
   ! MAXOSV - maximum size of osv
   ! OSVKEY - last osv file record written

   !  + + + COMMON BLOCKS + + +
   ! + + + COMMON BLOCKS- SCRTCH, VERSION MUTSIN1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i4, osvknd, osvkst, osvrec, sclu, sgrp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hsckfl, itable, omsg, omsti, putosv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   sclu = 371
   MEssu = FIle(1)

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99001) OPtno

      ! + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", 132("+"), /, " ", "PROCESSING MUTSIN OPERATION NO. ", i4)
   END IF

   IF (REsmfg/=1) THEN
      ! read the osv from osvfl
      ! - not implemented in this release of hspf
      ! initialize the entire osv area
      DO i = 1, Maxosv
         IPad(i) = -999
      END DO
   END IF

   MUtno = OPtno
   MEssu = FIle(1)
   MSgfl = FIle(15)

   DElt = Ndelt
   DO i = 1, 5
      DAtim(i) = Sdatim(i)
   END DO
   DO i = 1, 12
      NDay(i) = Ndamon(i)
   END DO

   STfg = 1
   UUnits = Emfg
   osvrec = 1
   ! following values are assigned so that subroutine addtim will
   ! work ok
   PIvl = 1
   PIvlno = 0
   NDays = daymnh(YR, MOn, NDay)

   ! get info for operation -- table-type mutsinfo
   i4 = 5
   CALL itable(i1, i1, i4, i1, MUtinf)
   ! check output file - if not open,
   ! then open it with a standard name
   IF (MUtfl > 0) CALL hsckfl(MUtfl)

   NCurv = NPt + NMn
   IF (NCurv < 1 .OR. NCurv > 20) THEN
      ! total no. of curves to be plotted is not within valid range
      CALL omsti(NCurv)
      sgrp = 21
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF
   IF (MIssfg == 2) THEN
      FIlval = -1.0E30
   ELSE
      FIlval = 0.0
   END IF

   ! write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   OPntab(7, OPno) = osvkst
   OPntab(8, OPno) = osvknd
   Osvkey = osvknd

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99002) OPtno
      99002 FORMAT(/, " FINISHED PROCESSING MUTSIN OPERATION NO. ", i4, /, " ", 132("+"))
   END IF

END SUBROUTINE pmutsn


SUBROUTINE ppltgn(Ndelt, Sdatim, Edatim, Ndamon, Emfg, Maxosv, Osvkey)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         file => crinv2_file, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev, &
         resmfg => crinv2_resmfg
   USE hspf_scratch_cpltg, ONLY: currec, &
         cuvdat, &
         datim, &
         delt, &
         glabl, &
         lablfg, &
         messu, &
         mon, &
         msgfl, &
         ncurv, &
         nday, &
         ndays, &
         nmn, &
         npt, &
         pivl, &
         pivlno, &
         plotfl, &
         pltflg, &
         pltinf, &
         pltno, &
         scale, &
         spivl, &
         spopno, &
         stfg, &
         typefg, &
         uunits, &
         yr
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! process the input for the pltgen module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(INOUT) :: Osvkey

   !  + + + ARGUMENT DEFINITIONS + + +
   ! NDELT  - simulation time interval in minutes
   ! SDATIM - starting date/time
   ! EDATIM - ending date/time
   ! NDAMON - no. of days in each month of calendar year
   ! EMFG   - english/metric units flag (english-1,metric-2)
   ! MAXOSV - maximum size of osv
   ! OSVKEY - last osv file record written

   !  + + + COMMON BLOCKS + + +
   ! + + + COMMON BLOCKS- SCRTCH, VERSION PLTGEN1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: blank
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER :: clen, cont, i, i1, i2, i4, i6, initfg, n, osvknd, osvkst, osvrec, plvx, sclu, sgrp, &
         & trncod
   CHARACTER(1), DIMENSION(24) :: kwdlb1
   CHARACTER(4), DIMENSION(6) :: kwdlib

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1), (kwdlib, kwdlb1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hedtsf, hsckfl, itable, omsg, omstc, omsti, putosv, rtable, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   blank = "    "
   sclu = 371
   MEssu = FIle(1)

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99003) OPtno

      ! + + + OUTPUT FORMATS + + +
      99003 FORMAT(/, " ", 132("+"), /, " PROCESSING PLTGEN OPERATION NO. ", i4)
   END IF

   IF (REsmfg/=1) THEN
      ! read the osv from osvfl
      ! - not implemented in this release of hspf
      ! initialize the entire osv area used
      DO i = 1, Maxosv
         IPad(i) = -999
      END DO
   END IF

   PLtno = OPtno
   MEssu = FIle(1)
   MSgfl = FIle(15)

   DElt = Ndelt
   DO i = 1, 5
      DAtim(i) = Sdatim(i)
   END DO
   DO i = 1, 12
      NDay(i) = Ndamon(i)
   END DO

   STfg = 1
   SPivl = 0
   SPopno = OPno
   UUnits = Emfg
   osvrec = 3
   PLtflg = 1
   ! following values are assigned so that subroutine addtim will
   ! work ok
   PIvl = 1
   PIvlno = 0
   NDays = daymnh(YR, MOn, NDay)

   ! get info on time series to be plotted -- table-type plotinfo
   i4 = 7
   CALL itable(i1, i1, i4, i1, PLtinf)

   ! check output file - if not open, then open it with a standard name
   IF (PLotfl > 0) THEN
      ! check that file is open

      IF (TYpefg == 1) THEN
         ! indicate that this is a pltgen file for vax special case
         plvx = PLotfl + 9999
      ELSE
         ! indicate that this is a dtsf or ptsf file for feq
         plvx = PLotfl - 9999
      END IF
      CALL hsckfl(plvx)
   END IF

   ! check that total no. of curves to be plotted is within valid range
   ! we need pivl for write interval,
   ! but it is read in table plotinfo for user case
   PIvl = NCurv
   ! zero input - default to one
   IF (PIvl == 0) PIvl = 1
   NCurv = NPt + NMn

   IF (TYpefg == 1) THEN
      ! original format
      IF ((NCurv < 1) .OR. (NCurv > 20)) THEN
         ! error - bad total number of curves
         CALL omsti(NCurv)
         sgrp = 31
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   ELSE IF (TYpefg == 2 .OR. TYpefg == 4) THEN
      ! dtsf format
      IF (NPt > 0) THEN
         ! error - dtsf is mean-valued only
         CALL omsti(NPt)
         sgrp = 34
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   ELSE IF (TYpefg == 3) THEN
      ! ptsf format
      IF (NMn > 0) THEN
         ! error - ptsf is point valued only
         CALL omsti(NMn)
         sgrp = 35
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
      IF (NPt > 1) THEN
         ! error - ptsf is single valued only
         CALL omsti(NPt)
         sgrp = 36
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   END IF

   ! read transformation keyword library
   sgrp = 32
   initfg = 1
   clen = 80
   CALL wmsgtt(MSgfl, sclu, sgrp, initfg, clen, chstr1, cont)

   READ(chstr, 99001) kwdlib

   ! + + + INPUT FORMATS + + +
   99001 FORMAT(6(a4, 1X))

   IF (LAblfg/=(-1)) THEN
      ! plot label is required
      ! get general labels for plot -- table-type gen-labels
      i2 = 2
      i4 = 15
      CALL itable(i2, i1, i4, i1, GLabl)
   ELSE
      ! general label fields are blank
      DO i = 1, 15
         READ(blank, 99005) GLabl(i)
      END DO
   END IF

   ! get scale info -- table-type scaling
   i2 = 3
   i4 = 4
   CALL rtable(i2, i1, i4, i1, SCale)

   ! get info for each individual curve on plot -- table-type curv-data
   DO n = 1, NCurv
      i2 = 4
      i4 = 8
      CALL itable(i2, n, i4, i1, CUvdat(1, n))
      ! check transformation keyword
      WRITE(chstr(1:4), 99005) CUvdat(8, n)
      i4 = 4
      i6 = 6
      trncod = chkstr(i4, i6, chstr1, kwdlb1)
      IF (trncod == 0) THEN
         ! invalid keyword
         WRITE(chstr, 99005) CUvdat(8, n)
         i4 = 4
         CALL omstc(i4, chstr1)
         sgrp = 33
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      ELSE
         ! check for default
         IF (trncod == 6) THEN
            trncod = 1
            READ(kwdlib(1), 99002) CUvdat(8, n)
            99002 FORMAT(a4)
         END IF
         CUvdat(9, n) = trncod
      END IF
   END DO

   ! write header for feq dtsf format
   IF (TYpefg == 2 .OR. TYpefg == 4) CALL hedtsf(PLotfl, Ndelt, Ndamon, GLabl, NMn, CUvdat, Sdatim,&
         & Edatim, TYpefg, CUrrec)

   ! write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   OPntab(7, OPno) = osvkst
   OPntab(8, OPno) = osvknd
   Osvkey = osvknd

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99004) OPtno
      99004 FORMAT(/, " FINISHED PROCESSING PLTGEN OPERATION NO. ", i4, /, " ", 132("+"))
   END IF
   99005 FORMAT(a4)

END SUBROUTINE ppltgn


SUBROUTINE hedtsf(Plotfl, Ndelt, Ndamon, Glabl, Nmn, Cuvdat, Sdatim, Edatim, Typefg, Currec)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Write header for FEQ DTSF file (TYPEFG=2 or 4).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Plotfl
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN), DIMENSION(15) :: Glabl
   INTEGER, INTENT(IN) :: Nmn
   INTEGER, INTENT(IN), DIMENSION(9, Nmn) :: Cuvdat
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Typefg
   INTEGER, INTENT(INOUT) :: Currec

   !  + + + ARGUMENT DEFINITIONS + + +
   ! PLOTFL - fortran unit number of pltgen output file
   ! NDELT  - number of minutes of run interval
   ! NDAMON - no. of days in each month of calendar year
   ! GLABL  - character label for entire file
   ! NMN    - number of (mean-valued) time series
   ! CUVDAT - character label for each time series
   ! SDATIM - starting date/time
   ! EDATIM - ending date/time
   ! TYPEFG - orginal (TYPEFG=2) or revised (TYPEFG=4)
   ! CURREC - current record number on DTSF file (TYPEFG=4)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0, i1, i12, i5
   INTEGER, DIMENSION(5), SAVE :: nuledt, nulsdt

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ctime, dum1, dum2, dum3, dum4, dum5, dum6, dum7, dum8, dy, hr, i, len, llen, mi, mo, &
         & n, nhead, nstep, sc, yr
   REAL(KIND=REAL64) :: dyfrac, ejtime, njtime, sjtime
   INTEGER, DIMENSION(106) :: irec
   CHARACTER(64) :: lfile
   LOGICAL :: lopen
   INTEGER, DIMENSION(5) :: nulldt
   INTEGER, DIMENSION(6) :: xdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i5, i12/0, 1, 5, 12/
   DATA nulsdt, nuledt/1859, 1, 1, 0, 0, 1859, 1, 3, 0, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, copyi, exdate, hdatin, mjdate, sydatm, timcvt, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! initialize record
   len = Nmn + 7
   CALL zipi(len, i0, irec)

   IF (Typefg == 4) THEN
      ! revised format, use direct acess file
      INQUIRE(Plotfl, OPENED=lopen, NAME=lfile)
      ! close file before opening
      IF (lopen .EQV. .TRUE.) CLOSE(Plotfl)
      ! determine record length and write it on 1st record
      llen = 4 * len
      WRITE(99, *) "PLTGEN: About to open ", lfile, " with length ", llen
      OPEN(Plotfl, FILE=lfile, STATUS="REPLACE", ACCESS="DIRECT", RECL=llen)
      WRITE(Plotfl, REC=1) llen, (irec(i), i = 2, len)
      WRITE(99, *) "PLTGEN: wrote LLEN and Dummy 0s, like this:"
      WRITE(99, *) "PLTGEN: ", llen, (irec(i), i = 1, 4)
   END IF

   ! write first record
   CALL sydatm(yr, mo, dy, hr, mi, sc)
   IF (yr < 90) THEN
      ! assume file created after 1999
      yr = yr + 2000
   ELSE
      ! assume file created before 2000
      yr = yr + 1900
   END IF
   ctime = hr * 100 + mi
   nhead = Nmn + 3
   IF (Typefg == 2) THEN
      WRITE(Plotfl) yr, mo, dy, ctime, nhead, Nmn, i1, (irec(i), i = 8, len)
   ELSE
      WRITE(Plotfl, REC=2) yr, mo, dy, ctime, nhead, Nmn, i1, (irec(i), i = 8, len)
   END IF

   ! write second record
   CALL exdate(Sdatim, xdat)
   xdat(6) = 0
   CALL timcvt(xdat)
   IF (Typefg == 2) THEN
      WRITE(Plotfl)(xdat(i), i = 1, 3), (Edatim(i), i = 1, 3), (irec(i), i = 7, len)
   ELSE
      WRITE(Plotfl, REC=3)(xdat(i), i = 1, 3), (Edatim(i), i = 1, 3), (irec(i), i = 7, len)
   END IF

   ! write tsf label record
   IF (len < 10) THEN
      ! only write part of label
      llen = len
   ELSE
      ! write whole label
      llen = 10
   END IF
   IF (Typefg == 2) THEN
      WRITE(Plotfl)(Glabl(i), i = 1, llen), (irec(i), i = 11, len)
   ELSE
      WRITE(Plotfl, REC=4)(Glabl(i), i = 1, llen), (irec(i), i = 11, len)
   END IF

   ! write dataset header records
   llen = 4
   DO n = 1, Nmn
      IF (Typefg == 2) THEN
         WRITE(Plotfl)(Cuvdat(i, n), i = 1, llen), (irec(i), i = 5, len)
      ELSE
         WRITE(Plotfl, REC=4 + n)(Cuvdat(i, n), i = 1, llen), (irec(i), i = 5, len)
      END IF
   END DO

   ! write null event

   ! write header line for null event
   CALL mjdate(nuledt, ejtime, dyfrac)
   CALL mjdate(nulsdt, sjtime, dyfrac)
   IF (Typefg == 2) THEN
      WRITE(Plotfl) -sjtime, dyfrac, (nulsdt(i), i = 1, 3), ejtime, (irec(i), i = 10, len)
   ELSE
      Currec = Nmn + 5
      WRITE(Plotfl, REC=Currec) -sjtime, dyfrac, (nulsdt(i), i = 1, 3), ejtime, &
            & (irec(i), i = 10, len)
   END IF

   ! write two days of zero flows for null event
   nstep = 2880 / Ndelt
   dum1 = 0
   CALL copyi(i5, nulsdt, nulldt)
   ! convert to internal format
   CALL hdatin(nulldt(1), nulldt(2), nulldt(3), nulldt(4), nulldt(5))
   DO n = 1, nstep
      CALL addtim(Ndelt, Ndamon, i1, i12, nulldt, dum1, dum2, dum3, dum4, dum5, dum6, dum7, dum8)
      CALL exdate(nulldt, xdat)
      CALL mjdate(xdat, njtime, dyfrac)
      xdat(6) = 0
      CALL timcvt(xdat)
      IF (Typefg == 2) THEN
         WRITE(Plotfl) njtime, dyfrac, (xdat(i), i = 1, 3), (irec(i), i = 8, len)
      ELSE
         WRITE(Plotfl, REC=Currec + n) njtime, dyfrac, (xdat(i), i = 1, 3), (irec(i), i = 8, len)
      END IF
   END DO

   ! write header line for main event
   CALL exdate(Edatim, xdat)
   CALL mjdate(xdat, ejtime, dyfrac)
   CALL exdate(Sdatim, xdat)
   CALL mjdate(xdat, sjtime, dyfrac)
   xdat(6) = 0
   CALL timcvt(xdat)
   IF (Typefg == 2) THEN
      WRITE(Plotfl) -sjtime, dyfrac, (xdat(i), i = 1, 3), ejtime, (irec(i), i = 10, len)
   ELSE
      Currec = Currec + nstep + 1
      WRITE(Plotfl, REC=Currec) -sjtime, dyfrac, (xdat(i), i = 1, 3), ejtime, (irec(i), i = 10, len)
      Currec = Currec + 1
   END IF

END SUBROUTINE hedtsf
