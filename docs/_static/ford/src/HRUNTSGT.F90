SUBROUTINE bcwupd(Inpend)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         deltat, &
         totcom, &
         tendr, &
         votsb, &
         votfrm, &
         bcwbti, &
         bcwnov, &
         year, &
         lpyrfg, &
         tyrend, &
         frmtim, &
         tzero, &
         tlast, &
         testfg, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         vobuff, &
         endbuf, &
         bcw
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Update the bcw and interpret the bcwbti (block type indicator)
   !     and nov (number of values).  called from fillws when last time
   !     frame in an tsb encountered, except when at end of inpad.
   !     Note: statements numbered 800-999 are installation dependent
   !     And may need to be modified

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Inpend

   !  + + + ARGUMENT DEFINITIONS + + +
   !     INPEND - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addr, sclu, sgrp, word, wordi, yr, yri
   INTEGER, DIMENSION(5) :: datim
   REAL :: wordr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(wordi, wordr, yri)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL bcwspl, fdatim, gtssrc, lpyear, omsg, omstd, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 233
   IF (TEstfg >= 2) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ENTERING BCWUPD")
      WRITE(MEssu, 99002) Inpend, FRmtim
      99002 FORMAT(3X, "INPAD END TIME AND CURRENT FRAME TIME=", 2I10)
   END IF

   !     Determine address of new bcw
   VOtsb = VOtfrm + TOtcom

   !     Get bcw
   addr = VOtsb + 1
   VOtfrm = addr
   IF ((addr <= VObuff) .OR. (addr > ENdbuf)) CALL gtssrc(addr)
   word = addr - VObuff
   IF (TEstfg >= 2) WRITE(MEssu, 99006) word

   wordr = TBuff(word)
   BCw = wordi
   !     Interpret new bcw
   IF (BCw == 0) THEN
      !       end of chronological data
      IF ((Inpend/=FRmtim) .OR. (TEndr/=FRmtim)) THEN
         CALL fdatim(FRmtim, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsti(BCw)
         CALL omsti(Inpend)
         CALL omsti(FRmtim)
         CALL omsti(TEndr)
         CALL omsti(FIle)
         sgrp = 1
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF
   END IF

   IF (BCw < 0) THEN
      !       end of year
      VOtfrm = iabs(BCw)
      YEar = YEar + 1
      CALL lpyear(YEar, LPyrfg)

      IF (TEstfg >= 1) WRITE(MEssu, 99003) YEar
      99003 FORMAT(3X, "NEW YEAR BEGUN:", i6)

      !       read first word of year
      !       get year at votfrm+ 1
      addr = VOtfrm + 1
      IF ((addr <= VObuff) .OR. (addr > ENdbuf)) CALL gtssrc(addr)
      word = addr - VObuff
      IF (TEstfg >= 2) WRITE(MEssu, 99006) word

      wordr = TBuff(word)
      yr = yri
      !       check agreement between year and year in first word
      IF (YEar/=yr) THEN
         IF (TEstfg >= 2) WRITE(MEssu, 99005) YEar, yr
         99005 FORMAT(3X, "CURRENT YEAR BEING PROCESSED=", i6, 3X, "YEAR READ FROM TSS=", i6)
         CALL fdatim(FRmtim, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsti(YEar)
         CALL omsti(yr)
         CALL omsti(FIle)
         sgrp = 2
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF

      !       get new bcw
      !       bcw should be > 0
      !       increment from virtual origin of year to bcw
      VOtfrm = VOtfrm + 2
      VOtsb = VOtfrm - 1
      !       get bcw at votfrm
      addr = VOtfrm
      IF ((addr <= VObuff) .OR. (addr > ENdbuf)) CALL gtssrc(addr)
      word = addr - VObuff
      IF (TEstfg >= 2) WRITE(MEssu, 99006) word

      wordr = TBuff(word)
      BCw = wordi
   END IF

   IF (BCw > 0) THEN

      !       split up bcw
      CALL bcwspl(wordi, BCwbti, BCwnov)
      TZero = TLast
      wordi = BCwnov
      TLast = TZero + (wordi - 1) * DEltat

      IF (TEstfg >= 2) WRITE(MEssu, 99004) TZero, TLast
      99004 FORMAT(3X, "NEW FRAME START AND END TIMES=", 2I10)

      FRmtim = TZero
   END IF
   99006 FORMAT(3X, "WORD IN TBUFF=", i6)

END SUBROUTINE bcwupd


!     4.1.1.2

SUBROUTINE fillws(Inpend)
   USE hspf_tss_scratch_state, ONLY: &
         ncomps, &
         file, &
         deltat, &
         totcom, &
         votfrm, &
         bcwbti, &
         year, &
         tyrend, &
         frmtim, &
         tzero, &
         tlast, &
         offset, &
         stkind, &
         xold, &
         xnew, &
         xzero, &
         xlast, &
         txold, &
         txnew, &
         suitfg, &
         testfg, &
         undef, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         vobuff, &
         endbuf
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Fill workspace with one time frame by moving data values from
   !     tss buffer for each component.

   !     Workspace is an area consisting of six vectors: xold, xvar,
   !     xnew, xtrn, xzero, and xlast.
   !       xold is the source point value immediately preceding the
   !     time point of interest
   !       xnew is the source value at or immediately following the
   !     time point of interest
   !       xvar is the current state from agg/disagg of the target
   !     value being constructed
   !       xtrn is used for linear transformation input or output
   !       xzero contains the xo values from a tsb for linear compressed
   !     data
   !       xlast contains the last values from a tsb for compressed
   !     data

   !     There will be a time field for each of xold,xnew, xzero, and
   !     xlast.  this field contains the minute of the
   !     calendar year.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Inpend

   !  + + + ARGUMENT DEFINITIONS + + +
   !     INPEND - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addr, i, sclu, sgrp, word
   INTEGER, DIMENSION(5) :: datim
   REAL :: offst, wid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL bcwupd, fdatim, gtssrc, omsg, omstd, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 233
   IF (TEstfg >= 2) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ENTERING FILLWS")
      WRITE(MEssu, 99002) TXnew, FRmtim
      99002 FORMAT(3X, "TXNEW (TIME OF CURRENT VALUE IN WORKSPACE=", i10, 3X, &
            "FRMTIM (TIME OF CURRENT FRAME)=", i10)
   END IF

   UNdef = -1.0E30

   !     Move xnew values to xold in workspace
   DO i = 1, NComps
      XOld(i) = XNew(i)
   END DO
   !     Following line commented out to fix interpolate bug
   !BRB  Txold= txnew
   !     Following line added to fix interpolate bug
   IF (TXold < 0) TXold = 0

   !     Case entry bcwbti
   SELECT CASE (BCwbti)
   CASE (1)
   CASE (2)
      GOTO 100
   CASE (3)
      GOTO 100
   CASE (4)

      !     Case linear variation
      FRmtim = TXnew

      DO i = 1, NComps
         !         get value at frame votfrm+offset(i)
         addr = VOtfrm + OFfset(i)
         IF ((addr <= VObuff) .OR. (addr > ENdbuf)) CALL gtssrc(addr)
         word = addr - VObuff

         IF (TEstfg >= 2) WRITE(MEssu, 99006) word

         !         put value into xzero(i)
         XZero(i) = TBuff(word)

         !         check suitability
         !         if (xzero(i) .ne. undef) go to 320
         IF ((abs(XZero(i) - UNdef)) <= 1.0E-5) THEN
            !           set flag off when undefined value encountered
            !           except for first mean value on inpad
            IF (i/=1 .OR. STkind(i)/=2) SUitfg = 0
         END IF
      END DO

      DO i = 1, NComps
         VOtfrm = VOtfrm + TOtcom
         !         get values at frame votfrm+offset(i)
         addr = VOtfrm + OFfset(i)
         IF ((addr <= VObuff) .OR. (addr > ENdbuf)) CALL gtssrc(addr)
         word = addr - VObuff

         IF (TEstfg >= 2) WRITE(MEssu, 99006) word

         !         put value into xlast(i)
         XLast(i) = TBuff(word)

         !         check suitability
         !         if (xlast(i) .ne. undef) go to 360
         IF ((abs(XLast(i) - UNdef)) <= 1.0E-5) THEN
            !           set flag off when undefined value encountered
            !           except for first mean value on inpad
            IF (i/=1 .OR. STkind(i)/=2) SUitfg = 0
         END IF
      END DO

      IF (TEstfg >= 2) THEN
         WRITE(MEssu, 99003)(XZero(i), i = 1, NComps)
         99003 FORMAT(3X, "LINEAR VARIATION COMPRESSION:     XZERO VALUES", /, 6X, (8E16.7))
         WRITE(MEssu, 99004)(XLast(i), i = 1, NComps)
         99004 FORMAT(6X, "XLAST VALUES:", /, 6X, (8E16.7))
      END IF

      DO i = 1, NComps
         !         interpolate for value using tzero and tlast
         offst = FRmtim - TZero
         wid = TLast - TZero
         XNew(i) = (XZero(i) * (wid - offst) + XLast(i) * offst) / wid
      END DO

      GOTO 200
   CASE (5)

      !     Case error
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsti(BCwbti)
      CALL omsti(FIle)
      sgrp = 3
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      GOTO 200
   END SELECT

   !     Case uncompressed
   IF (TXnew > FRmtim) THEN
      VOtfrm = VOtfrm + TOtcom
      FRmtim = FRmtim + DEltat
   ELSE IF (TXnew < FRmtim) THEN
      VOtfrm = VOtfrm - TOtcom
      FRmtim = FRmtim - DEltat
   END IF

   DO i = 1, NComps
      !         get value at votfrm+offset(i)
      addr = VOtfrm + OFfset(i)
      IF ((addr <= VObuff) .OR. (addr > ENdbuf)) CALL gtssrc(addr)
      word = addr - VObuff

      IF (TEstfg >= 2) WRITE(MEssu, 99006) word

      !         put value in workspace at xnew(i)
      XNew(i) = TBuff(word)

      !         check suitability undefined values not allowed
      !         if (xnew(i) .ne. undef) go to 120
      IF ((abs(XNew(i) - UNdef)) <= 1.0E-5) THEN
         !           set flag off when undefined value encountered
         !           except for first mean value on inpad
         IF (i/=1 .OR. STkind(i)/=2) SUitfg = 0
      END IF
   END DO

   GOTO 200

   !     Case compressed
   !       votfrm is correct. no update needed.
   100 FRmtim = TXnew

   !       transfer zeroes or undefined ncomps times unless at tlast
   IF (TXnew/=TLast) THEN

      DO i = 1, NComps
         !           put undefined value or zero in workspace at xnew(i)
         IF (BCwbti == 3) THEN
            !             undefined compression
            XNew(i) = UNdef
            !             set flag off when undefined value encountered
            !             except for first mean value on inpad
            IF (i/=1 .OR. STkind(i)/=2) SUitfg = 0
         ELSE
            !             zero compression
            XNew(i) = 0.0
         END IF

      END DO
   ELSE
      DO i = 1, NComps
         !           get value at votfrm+offset(i)
         addr = VOtfrm + OFfset(i)
         IF ((addr <= VObuff) .OR. (addr > ENdbuf)) CALL gtssrc(addr)
         word = addr - VObuff

         IF (TEstfg >= 2) WRITE(MEssu, 99006) word

         !           put value in workspace at xnew(i)
         XNew(i) = TBuff(word)

         !           check suitability
         !           if (xnew(i) .ne. undef) go to 160
         IF ((abs(XNew(i) - UNdef)) <= 1.0E-5) THEN
            !             set flag off when undefined value encountered
            !             except for first mean value on inpad
            IF (i/=1 .OR. STkind(i)/=2) SUitfg = 0
         END IF

      END DO
   END IF

   !     Endcase

   200 IF (TEstfg >= 2) WRITE(MEssu, 99005)(XNew(i), i = 1, NComps)
   99005 FORMAT(3X, "XNEW (CURRENT VALUES FROM TSS):", /, 6X, (8E16.7))

   !     Interpret next bcw as needed
   IF ((FRmtim == TLast) .AND. (FRmtim <= Inpend)) CALL bcwupd(Inpend)
   99006 FORMAT(3X, "WORD IN TBUFF=", i6)

END SUBROUTINE fillws


!     4.1.1

SUBROUTINE gettss(Delt, Width)
   USE hspf_tss_scratch_state, ONLY: &
         ncomps, &
         file, &
         deltat, &
         ltrnfg, &
         votsb, &
         inpstr, &
         year, &
         tyrend, &
         frmtim, &
         tzero, &
         tlast, &
         vopadr, &
         offset, &
         stkind, &
         sttran, &
         inmode, &
         a, &
         b, &
         xnew, &
         xvar, &
         txold, &
         txnew, &
         rratio, &
         ratio, &
         testfg, &
         msgfl, &
         messu, &
         knt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get values from tss. transform them and fill a row on
   !     the inpad for each component of this dataset

   !     NOTE: Statements with numbers 800-900 are installation
   !     dependent and may need to be modified

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Width

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - ???
   !     WIDTH  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addr, i, i4, inpend, inptim, wordi
   INTEGER, DIMENSION(1) :: split
   REAL :: wordr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(split, wordi), (split, wordr)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fillws, gtssrc, inmod, ltran, tfune, tfung, tfunl, xvinit

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (TEstfg >= 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ENTERING GETTSS")
      WRITE(MEssu, 99002) Delt, DEltat, NComps, Width, INpstr, TZero, TLast
      99002 FORMAT(3X, "INPAD DELTA TIME=", i6, 3X, "TSS DELTAT TIME=", i6, 3X, &
            "NO. OF COMPONENTS=", i6, 3X, "WIDTH=", i12, 3X, "INPAD START TIME=", i10, /, &
            3X, "TIME ZERO AND LAST (BEGINNING ", "AND END OF TIME FRAME)=", 2I10)
      WRITE(MEssu, 99004)
      99004 FORMAT(2X, "COMPONENT", 5X, "VOPADR  OFFSET  STKIND  STTRAN  ", "INMODE", 17X, "A", &
            17X, "B")
      DO i = 1, NComps
         WRITE(MEssu, 99005) i, VOpadr(i), OFfset(i), STkind(i), STtran(i), INmode(i), A(i), B(i)
         99005 FORMAT(3X, i6, 2X, i12, 4(2X, i6), 2E18.7)
      END DO
   END IF

   !     Read current bcw
   addr = VOtsb + 1
   CALL gtssrc(addr)

   !     Initialize inpad time to start time for inpad
   inptim = INpstr
   !     Calculate end time of inpad
   wordi = Width
   inpend = (wordi - 1) * Delt + INpstr

   !     Initialize workspace
   IF (INpstr == FRmtim) THEN
      !       set xnew to zero to prevent computational problems
      !       with point to mean transforms
      DO i = 1, NComps
         XNew(i) = 0.0
      END DO
      TXnew = INpstr - DEltat
   END IF

   IF (INpstr < FRmtim) THEN
      !       only when deltat > delt case
      TXnew = FRmtim - DEltat

      !       fill xnew with values from previous frame
      !       following line added to fix interpolate bug
      TXold = TXnew
      CALL fillws(inpend)
   END IF

   IF (TEstfg >= 2) WRITE(MEssu, 99003) inpend, TXnew
   99003 FORMAT(3X, "INPAD END TIME=", f10.2, 3X, &
         "TXNEW (TIME OF CURRENT VALUE IN WORK SPACE)=", f10.2)

   IF (DEltat == Delt) THEN
      !       tss time step=inpad time step

      DO i = 1, Width
         TXold = TXnew
         TXnew = inptim

         CALL fillws(inpend)
         CALL tfune

         !         perform linear transformation
         IF (LTrnfg == 1) CALL ltran(NComps, A, B, XVar)

         !         insert value on inpad
         CALL inmod(i)

         inptim = inptim + Delt
      END DO
   END IF

   IF (DEltat > Delt) THEN
      !       tss time step>inpad time step

      RAtio = DEltat / Delt
      i4 = RAtio
      RRatio = float(i4)
      DO i = 1, Width
         !         make sure proper values are in workspace
         IF (inptim > TXnew) THEN
            TXold = TXnew
            TXnew = TXnew + DEltat
            CALL fillws(inpend)
         END IF

         CALL tfung(inptim, DEltat)

         !         perform linear transformation
         IF (LTrnfg == 1) CALL ltran(NComps, A, B, XVar)

         !         insert value on inpad
         CALL inmod(i)

         inptim = inptim + Delt
      END DO
   END IF

   IF (DEltat < Delt) THEN
      !       tss time step< inpad time step

      RAtio = Delt / DEltat
      i4 = RAtio
      RRatio = float(i4)
      !       initialize the xvar values
      CALL xvinit(NComps, FIle, FRmtim, MEssu, STtran, TYrend, YEar, MSgfl, TEstfg, KNt, XVar)

      DO i = 1, Width
         !         dountil txnew=inptim
         DO WHILE (TXnew/=inptim)
            TXold = TXnew
            TXnew = TXnew + DEltat

            CALL fillws(inpend)
            CALL tfunl(inptim)
         END DO

         !         linear transformation
         IF (LTrnfg == 1) CALL ltran(NComps, A, B, XVar)

         !         place values in xvar into inpad
         CALL inmod(i)

         inptim = inptim + Delt

         !         reset the xvar values
         CALL xvinit(NComps, FIle, FRmtim, MEssu, STtran, TYrend, YEar, MSgfl, TEstfg, KNt, XVar)

      END DO
   END IF

END SUBROUTINE gettss


!     4.1.1.1

SUBROUTINE gtssrc(Addr)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         frec, &
         lrec, &
         year, &
         tyrend, &
         frmtim, &
         testfg, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         tssfl, &
         reclt, &
         trcno, &
         vobuff, &
         endbuf
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get a tssfl record as needed and place in buffer.

   !     Note: statements numbered 800-999 are installation dependent
   !     And may need to be altered

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Addr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ADDR   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER :: recno, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, omsg, omstd, omsti, rbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 233
   IF (TEstfg >= 2) WRITE(MEssu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING GTSSRC")

   !     Vobuff is virtual origin of present contents of tbuff
   !     Trcno is record number in tbuff

   !     Addr is the desired address (not virtual origin)
   !     Calculate new record number
   recno = (Addr - 1) / REclt + FRec

   !     Check record number in dataset
   IF ((recno < FRec) .OR. (recno > LRec)) THEN
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsti(recno)
      CALL omsti(FRec)
      CALL omsti(LRec)
      CALL omsti(FIle)
      sgrp = 4
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      WRITE(MEssu, 99002) recno, FRec, LRec, FIle
   END IF

   CALL rbuff(recno, REclt, TSsfl, TBuff)
   TRcno = recno
   VObuff = (TRcno - FRec) * REclt
   ENdbuf = VObuff + REclt

   IF (TEstfg >= 3) WRITE(MEssu, 99002) Addr, TRcno
   99002 FORMAT(1X, "*", "ADDRESS WANTED=", i12, 3X, "RECORD NO.=", i12, 29X, "*")

END SUBROUTINE gtssrc


!     1.2.17

SUBROUTINE wbuff(Rec, Recl, Tssfl, Buff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Write contents of buff to rec-th record of file tssfl

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rec
   INTEGER, INTENT(IN) :: Recl
   INTEGER, INTENT(IN) :: Tssfl
   REAL, INTENT(IN), DIMENSION(Recl) :: Buff

   !  + + + ARGUMENT DEFINITIONS + + +
   !     REC    - ???
   !     RECL   - ???
   !     TSSFL  - fortran unit number of time series store file
   !     BUFF   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   WRITE(Tssfl, REC=Rec) Buff

END SUBROUTINE wbuff
