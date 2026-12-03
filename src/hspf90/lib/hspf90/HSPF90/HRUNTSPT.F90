SUBROUTINE gtword(Addr, Word)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         frec, &
         lrec, &
         year, &
         tyrend, &
         frmtim, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         tssfl, &
         badr, &
         bmtflg, &
         reclt, &
         trcno, &
         vobuff, &
         endbuf
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get a word from the tss dataset at the given address.
   !     current buffer must be valid and available for reuse
   !     this subroutine is closely related to gword.
   !     any bugs detected here may be present there.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Addr
   INTEGER, INTENT(OUT) :: Word

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ADDR   - ???
   !     WORD   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER :: recno, sclu, sgrp, wordi
   REAL :: wordr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(wordi, wordr)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, omsg, omstd, omsti, rbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 235
   IF (Addr < 1) THEN
      !       program bug
      !       buffer underflow
      sgrp = 24
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF

   recno = (Addr - 1) / REclt + FRec
   IF (recno > LRec) THEN
      !       error
      !       attempt to obtain data beyond upper limit of dataset
      sgrp = 25
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF

   IF (recno/=TRcno) THEN
      CALL rbuff(recno, REclt, TSsfl, TBuff)
      TRcno = recno
      VObuff = (TRcno - FRec) * REclt
      ENdbuf = VObuff + REclt
      BMtflg = 0
      BAdr = 1
   END IF

   !     get the word from the buffer
   wordr = TBuff(Addr - VObuff)
   Word = wordi

END SUBROUTINE gtword


!     4.3.1.2

SUBROUTINE bufint(Vtsb, Vtfrm)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         frec, &
         lrec, &
         totcom, &
         year, &
         tyrend, &
         frmtim, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         tssfl, &
         badr, &
         blen, &
         bmtflg, &
         extf, &
         reclt, &
         trcno, &
         vobuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Initialize the buffer/extension from the tss

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Vtsb
   INTEGER, INTENT(IN) :: Vtfrm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VTSB   - ???
   !     VTFRM  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER :: lword, recbcw, recfrm, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, omsg, omstd, omsti, rbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     check the state of the buffer

   sclu = 235
   IF (BMtflg/=1) THEN
      !       program bug
      !       invalid buffer state
      sgrp = 17
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   ELSE
      BMtflg = 0
   END IF

   recbcw = FRec + Vtsb / REclt
   recfrm = FRec + Vtfrm / REclt

   IF (recbcw < FRec) THEN
      !       error
      !       dataset underflow
      sgrp = 18
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   ELSE IF (recbcw > LRec) THEN
      !         error
      !         dataset overflow
      sgrp = 19
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF
   IF (recfrm < FRec) THEN
      !       error
      !       dataset underflow
      sgrp = 18
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   ELSE IF (recfrm > LRec) THEN
      !         error
      !         dataset overflow
      sgrp = 19
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF

   !     finally fill the buffer/extension

   IF (recbcw == recfrm) THEN
      CALL rbuff(recbcw, REclt, TSsfl, TBuff)
      VObuff = (recbcw - FRec) * REclt
      TRcno = recbcw
      BAdr = Vtfrm - VObuff
      EXtf = 0
   ELSE IF (recbcw + 1/=recfrm) THEN
      !         program bug
      !         buffer/extension does not contain the tsb
      sgrp = 21
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   ELSE
      !         read extension
      CALL rbuff(recfrm, REclt, TSsfl, TBuff)
      VObuff = (recfrm - FRec) * REclt
      TRcno = recfrm
      !         transfer extension to proper point in tbuff

      lword = Vtfrm - VObuff
      IF ((lword + REclt + TOtcom) > BLen) THEN
         !           program bug
         !           buffer overflow
         sgrp = 20
         CALL fdatim(FRmtim, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF
      !     whiledo lword>0
      DO WHILE ((lword > 0))
         TBuff(lword + REclt) = TBuff(lword)
         lword = lword - 1
      END DO
      !         read the buffer
      CALL rbuff(recbcw, REclt, TSsfl, TBuff)
      VObuff = (recbcw - FRec) * REclt
      TRcno = recbcw
      BAdr = Vtfrm - VObuff
      EXtf = 1
   END IF

END SUBROUTINE bufint


!     4.3.1.3.3.1

SUBROUTINE clstsb
   USE hspf_tss_scratch_state, ONLY: totcom, &
         votsb, &
         volfrm, &
         votfrm, &
         bcwbti, &
         bcwnov, &
         xvar, &
         cwf, &
         forflg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Close a tsb.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: n, wordi
   INTEGER, DIMENSION(20) :: off
   REAL, DIMENSION(20) :: wordr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(wordi, wordr(1))

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: bcwcal

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ptval

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   off(1) = 0
   FOrflg = 0

   IF (BCwbti == 2 .OR. BCwbti == 3) THEN

      !       write terminating frame for compressed block
      !       this frame is already included in bcwnov

      CWf = 0

      CALL ptval(TOtcom, off, XVar, VOtfrm)
      VOlfrm = VOtfrm

      VOtfrm = VOtfrm + TOtcom
   END IF

   !     write bcw for the tsb

   CWf = 1
   n = 1
   wordi = bcwcal(BCwbti, BCwnov)

   CALL ptval(n, off, wordr, VOtsb)

END SUBROUTINE clstsb


!     4.3.1.3

SUBROUTINE filtss(Comp, Nts)
   USE hspf_tss_scratch_state, ONLY: &
         amode, &
         file, &
         deltat, &
         totcom, &
         gapval, &
         bcwbti, &
         bcwnov, &
         year, &
         tyrend, &
         frmtim, &
         tlast, &
         ucnt, &
         zcnt, &
         offset, &
         xvar, &
         txvar, &
         uflag, &
         zflag, &
         msgfl, &
         messu, &
         knt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Put xvar into the tss with all its ramifications.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Comp
   INTEGER, INTENT(IN) :: Nts

   !  + + + ARGUMENT DEFINITIONS + + +
   !     COMP   - ???
   !     NTS    - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bti, dumr4, sclu, sgrp
   INTEGER, DIMENSION(5) :: datim

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, finis, omsg, omstd, omsti, replc, squish, xvexp, xvput

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 235
   IF (TXvar/=FRmtim) THEN
      !       program bug
      !       txvar not= frmtim
      sgrp = 1
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF

   IF (AMode/=3) THEN

      !       add or insert amode

      IF (Nts/=TOtcom) CALL xvexp(Nts, TOtcom, GApval, XVar, OFfset)

      SELECT CASE (Comp)
      CASE (1)
      CASE (2)

         !         compressed

         SELECT CASE (BCwbti)
         CASE (1)
         CASE (2)

            !             zero compressed tsb
            !               add the value to the compressed tsb
            BCwnov = BCwnov + 1
            TLast = TLast + DEltat
            FRmtim = FRmtim + DEltat
            !               force closing of current tsb in finis
            IF (UFlag == 1) ZFlag = -1
            CALL finis
            RETURN
         CASE (3)

            !             undefined compressed tsb
            !               add the value to the compressed tsb
            BCwnov = BCwnov + 1
            TLast = TLast + DEltat
            FRmtim = FRmtim + DEltat
            !               force closing of current tsb in finis
            IF (ZFlag == 1) UFlag = -1
            CALL finis
            RETURN
         CASE (4)

            !             linear variation
            !               program bug
            !               linear variation bti encountered when
            !               such bti's are not yet supported
            sgrp = 2
            CALL fdatim(FRmtim, YEar, TYrend, datim)
            CALL omstd(datim)
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)

            RETURN
         END SELECT

         !             uncompressed tsb
         CALL xvput
         IF (ZFlag/=1) THEN
            ZCnt = 0
            IF (UFlag/=1) THEN
               UCnt = 0
            ELSE
               UCnt = UCnt + 1
               dumr4 = UCnt - 2
               IF (dumr4 * TOtcom > 2) THEN
                  !                     compress the tsb because we have
                  !                     enough consecutive undefined frames
                  bti = 3
                  CALL squish(UCnt, bti)
               END IF
            END IF
         ELSE
            UCnt = 0
            ZCnt = ZCnt + 1
            dumr4 = ZCnt - 2
            IF (dumr4 * TOtcom > 2) THEN
               !                   compress the tsb because we have
               !                   enough consecutive zero frames
               bti = 2
               CALL squish(ZCnt, bti)
            END IF
         END IF
         CALL finis
         RETURN
      CASE (3)

         !         linear variation
         !           program bug
         !           linear variation compression selected when
         !           such compression is not yet supported
         sgrp = 3
         CALL fdatim(FRmtim, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
         RETURN
      END SELECT

      !         uncompressed
      !           check for forced change in compression mode
      !           forced change used to enable compressed
      !            leading or trailing gaps in an otherwise
      !            uncompressed dataset
      IF (BCwbti == 1) THEN
         CALL xvput
         CALL finis
      ELSE
         !             we can close the tsb because bcwbti not= 1
         !              occurs iff bcwnov >= 2
         ZFlag = 0
         UFlag = 0
         !             add values to the compressed tsb
         !             finis writes the full frame when
         !             it calls clstsb
         BCwnov = BCwnov + 1
         TLast = TLast + DEltat
         FRmtim = FRmtim + DEltat
         CALL finis
      END IF
   ELSE

      CALL replc(OFfset, Nts)
   END IF

END SUBROUTINE filtss


!     4.3.1.3.3

SUBROUTINE finis
   USE hspf_tss_scratch_state, ONLY: &
         frec, &
         tendr, &
         votsb, &
         votfrm, &
         bcwbti, &
         bcwnov, &
         year, &
         lpyrfg, &
         tyrend, &
         tlast, &
         uflag, &
         zflag, &
         tssfl, &
         cwf, &
         forflg, &
         extf, &
         reclt, &
         bcw
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Close tsbs as needed and update labels and control words.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: n, vonxyr, wordi
   INTEGER, DIMENSION(20) :: off
   INTEGER, DIMENSION(1) :: split
   REAL, DIMENSION(20) :: wordr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(wordi, wordr(1)), (wordi, split(1))

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL bufint, clstsb, lpyear, newtsb, ptval, updlab

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (TLast == TYrend) THEN
      !       end of calendar year

      CALL clstsb

      IF (TLast < TEndr) THEN

         !         close the year, update label, and initiate new year

         !         vo of final word for the year
         n = 1

         off(1) = 0
         VOtsb = VOtfrm
         !         virtural origin of the next year
         BCw = -(VOtsb + 1)
         wordi = BCw
         FOrflg = 1

         CALL ptval(n, off(1), wordr(1), VOtsb)

         !         update the dataset label for the year just completed

         CALL updlab(BCw, REclt, FRec, TSsfl, YEar)

         !         reinitialize buffer -- compute virtual origin of the
         !          next year

         vonxyr = iabs(BCw)

         CALL bufint(vonxyr, vonxyr)

         !         update year and tyrend

         YEar = YEar + 1
         TYrend = TYrend + 525600

         CALL lpyear(YEar, LPyrfg)
         IF (LPyrfg == 1) TYrend = TYrend + 1440

         !         initiate the new year -- note split(1) overlays bcw

         split(1) = YEar
         FOrflg = 0
         CWf = 0
         n = 1
         off(1) = 0

         CALL ptval(n, off(1), wordr(1), vonxyr)

         !         initiate new tsb -- get votfrm for use by newtsb

         VOtfrm = vonxyr + 1

         CALL newtsb
      ELSE
         !         end of processing -- close year, update label

         BCw = 0
         wordi = BCw
         n = 1
         off(1) = 0
         FOrflg = 1
         VOtsb = VOtfrm
         CALL ptval(n, off, wordr, VOtsb)
         BCw = VOtsb + 1

         CALL updlab(BCw, REclt, FRec, TSsfl, YEar)
      END IF

      !       not end of calendar year

   ELSE IF (BCwnov == 32767) THEN
      CALL clstsb
      CALL newtsb
   ELSE IF (BCwnov > 1) THEN
      IF (EXtf == 1) THEN
         CALL clstsb
         CALL newtsb
      ELSE IF (BCwbti/=1) THEN
         IF ((ZFlag + UFlag) == 0) THEN
            CALL clstsb
            CALL newtsb
         END IF
      END IF
   END IF

END SUBROUTINE finis


!     4.3.1.4

SUBROUTINE hframe(Delt)
   USE hspf_tss_scratch_state, ONLY: &
         ncomps, &
         deltat, &
         gapval, &
         bcwnov, &
         inpstr, &
         vopadr, &
         stkind, &
         xvar, &
         txvar, &
         uflag, &
         zflag, &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute initial frame from inpad for puttss.
   !     called if inpad start time matches a time point
   !     represented in the dataset

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - simulation time interval in minutes

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   TXvar = INpstr

   IF (Delt == DEltat) THEN

      DO j = 1, NComps
         XVar(j) = GApval
         !           point kinds -- same is only valid functional
         IF (STkind(j) == 1) XVar(j) = PAd(VOpadr(j) + 1)

      END DO

   ELSE IF (Delt > DEltat) THEN
      DO j = 1, NComps
         XVar(j) = GApval
         !             point kinds and interpolate is only valid functional
         IF (STkind(j) == 1) XVar(j) = PAd(VOpadr(j) + 1)

      END DO

   ELSE IF (BCwnov == 0) THEN
      DO j = 1, NComps
         XVar(j) = GApval
         !               point kinds -- only valid functional is last
         IF (STkind(j) == 1) XVar(j) = PAd(VOpadr(j) + 1)
      END DO
   END IF

   !     check for zero/undefined frame
   ZFlag = 1
   UFlag = 1
   DO j = 1, NComps
      IF ((abs(XVar(j))) > 0.0) ZFlag = 0
      IF (XVar(j) > -1.0E15) UFlag = 0
   END DO
END SUBROUTINE hframe


!     4.3.1.3.3.3

SUBROUTINE newtsb
   USE hspf_tss_scratch_state, ONLY: &
         deltat, &
         compr, &
         totcom, &
         votsb, &
         votfrm, &
         bcwbti, &
         bcwnov, &
         frmtim, &
         tzero, &
         tlast, &
         ucnt, &
         zcnt, &
         xvar, &
         uflag, &
         zflag, &
         cwf, &
         forflg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Create the bcw and update control values for a new
   !     uncompressed tsb.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(20) :: off

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ptval

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   BCwnov = 1
   BCwbti = 1
   VOtsb = VOtfrm
   TZero = TLast
   FRmtim = TZero + DEltat
   VOtfrm = VOtfrm + 1
   off(1) = 0
   CWf = 0
   FOrflg = 0

   !     write initial frame of tsb-bcw is written when tsb
   !     is closed.
   !     we cannot set mean values to undefined because we do not
   !     have information on the location of the mean values in the
   !     frame.  the instruction contains only information on the
   !     values being transfered.

   CALL ptval(TOtcom, off, XVar, VOtfrm)

   VOtfrm = VOtfrm + TOtcom
   !     set counters for potential compressed frames

   UCnt = 0
   ZCnt = 0

   IF (COmpr == 2) THEN

      IF (ZFlag == 1) ZCnt = 1
      IF (UFlag == 1) UCnt = 1
   END IF

   !     clean up possible negative flags
   IF (ZFlag < 0) ZFlag = 0
   IF (UFlag < 0) UFlag = 0

END SUBROUTINE newtsb


!     4.3.1.1

SUBROUTINE ptfram(Vofrm)
   USE hspf_tss_scratch_state, ONLY: ncomps, &
         offset, &
         stkind, &
         xvar, &
         tbuff, &
         tssfl, &
         bmtflg, &
         reclt, &
         trcno
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Update any point values in the frame given by vofrm taking
   !     values from xvar.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Vofrm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VOFRM  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j, n
   INTEGER, DIMENSION(20) :: off

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL bufint, rput, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     select the point kind series

   n = 0
   DO j = 1, NComps
      IF (STkind(j) == 1) THEN
         n = n + 1
         off(n) = OFfset(j)
      END IF
   END DO

   IF (n > 0) THEN
      CALL bufint(Vofrm, Vofrm)
      CALL rput(n, off, XVar, Vofrm)
      CALL wbuff(TRcno, REclt, TSsfl, TBuff)

      BMtflg = 1
   END IF

END SUBROUTINE ptfram


!     4.3.1.03

SUBROUTINE ptval(N, Off, Val, Vo)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         lrec, &
         year, &
         tyrend, &
         frmtim, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         tssfl, &
         badr, &
         blen, &
         cwf, &
         forflg, &
         bmtflg, &
         extf, &
         reclt, &
         trcno, &
         vobuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Put one or more values into the buffer/extension and write
   !     to the tss as necessary

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: N
   INTEGER, INTENT(IN), DIMENSION(20) :: Off
   REAL, INTENT(IN), DIMENSION(20) :: Val
   INTEGER, INTENT(IN) :: Vo

   !  + + + ARGUMENT DEFINITIONS + + +
   !     N      - ???
   !     OFF    - ???
   !     VAL    - ???
   !     VO     - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER :: i, j, nvo, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, mext, omsg, omstd, omsti, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     check buffer state

   sclu = 235
   IF (BMtflg == 1) THEN
      !       program bug
      !       invalid buffer state
      sgrp = 13
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF

   !     compute virtual origin for buffer operations

   nvo = Vo - VObuff
   IF (nvo < 0) THEN
      !       program bug
      !       buffer underflow
      sgrp = 14
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF
   IF (Off(1) <= 0) THEN
      IF (nvo + N > BLen) THEN
         !         program bug
         !         buffer/extension overflow
         sgrp = 15
         CALL fdatim(FRmtim, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF
   ELSE IF (nvo + Off(N) > BLen) THEN
      !         program bug
      !         buffer/extension overflow
      sgrp = 15
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF

   !     put values into the buffer/extension

   IF (Off(1)/=0) THEN
      DO i = 1, N
         j = nvo + Off(i)
         TBuff(j) = Val(i)
      END DO
   ELSE
      DO i = 1, N
         j = nvo + i
         TBuff(j) = Val(i)
      END DO
   END IF

   !     update buffer overflow detector and set extf as needed

   IF (j > BAdr) BAdr = j
   IF (BAdr > REclt) EXtf = 1

   IF (FOrflg == 1) THEN
      !       write buffer/extension
      BMtflg = 1
      CALL wbuff(TRcno, REclt, TSsfl, TBuff)
      VObuff = VObuff + REclt

      !       move extension into buffer

      CALL mext(REclt, BLen, BAdr, TBuff)

      !       write buffer again

      IF (BAdr > 0) THEN
         TRcno = TRcno + 1
         IF (TRcno > LRec) THEN
            !           error
            !           dataset overflow
            sgrp = 16
            CALL fdatim(FRmtim, YEar, TYrend, datim)
            CALL omstd(datim)
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
         END IF
         CALL wbuff(TRcno, REclt, TSsfl, TBuff)
      END IF
      !       write buffer and move extension if buffer is full and
      !       tsb is complete

   ELSE IF (EXtf == 1) THEN
      IF (CWf == 1) THEN
         EXtf = 0
         CALL wbuff(TRcno, REclt, TSsfl, TBuff)
         CALL mext(REclt, BLen, BAdr, TBuff)
         TRcno = TRcno + 1
         IF (TRcno > LRec) THEN
            !             error
            !             dataset overflow
            sgrp = 16
            CALL fdatim(FRmtim, YEar, TYrend, datim)
            CALL omstd(datim)
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
         END IF
         VObuff = VObuff + REclt
      END IF
   END IF

END SUBROUTINE ptval


!     4.3.1

SUBROUTINE puttss(Fstcal, Lstcal, Delt, Width)
   USE hspf_tss_scratch_state, ONLY: &
         amode, &
         ncomps, &
         file, &
         deltat, &
         compr, &
         totcom, &
         lgap, &
         tgap, &
         gapval, &
         ltrnfg, &
         votsb, &
         volfrm, &
         votfrm, &
         inpstr, &
         year, &
         nrem, &
         tyrend, &
         frmtim, &
         vopadr, &
         offset, &
         stkind, &
         sttran, &
         a, &
         b, &
         pvar, &
         xold, &
         xnew, &
         xvar, &
         txold, &
         txnew, &
         txvar, &
         rratio, &
         ratio, &
         testfg, &
         uflag, &
         zflag, &
         msgfl, &
         messu, &
         knt, &
         bmtflg, &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Take time frames from the pad, perform functional
   !     operations and place resulting time frame into the tss

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fstcal
   INTEGER, INTENT(IN) :: Lstcal
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Width

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FSTCAL - flag indicating first interval of run
   !     LSTCAL - flag indicating last interval of run
   !     DELT   - simulation time interval in minutes
   !     WIDTH  - inpad width

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: comprs, i, i4, ilim, inptim, j, n
   INTEGER, DIMENSION(20) :: off
   REAL :: xv

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL bufint, filtss, hframe, ltran, ptfram, replc, tfune, tfung, tfunl, wfbuff, xvinit

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set buffer empty flag to 'on'
   BMtflg = 1

   IF (Fstcal/=1) THEN

      !       not first call
      !       initialize the buffer
      CALL bufint(VOtsb, VOtfrm)
   ELSE
      !       first call

      IF (iabs(LGap) > 0) THEN
         !         initialize xvar with user selected value for gaps
         !         set flags describing contents of xvar
         IF ((abs(GApval)) > 0.0) THEN
            ZFlag = 0
            UFlag = 1
         ELSE
            ZFlag = 1
            UFlag = 0
         END IF
         DO i = 1, TOtcom
            XVar(i) = GApval
         END DO

         !           update point values in previous frame
         IF (VOlfrm > 0) CALL ptfram(VOlfrm)

         !         fill the gap at start of calendar year
         !         replace access mode does not permit gaps

         CALL bufint(VOtsb, VOtfrm)

         !         select compression mode for the gap

         comprs = COmpr
         IF (COmpr == 1 .AND. LGap < 0) comprs = 2

         !         leading gaps can only exist in the year at
         !         start of run
         TXvar = 0
         ilim = iabs(LGap)
         DO i = 1, ilim
            CALL filtss(comprs, TOtcom)
            TXvar = TXvar + DEltat
         END DO

         !         compute initial frame and write to tss if times match

         IF (NRem == DEltat / Delt) THEN
            !           times match
            CALL hframe(Delt)

            CALL filtss(COmpr, NComps)
         END IF
      ELSE IF (NRem/=DEltat / Delt) THEN
         CALL bufint(VOtsb, VOtfrm)
      ELSE
         !           times match
         CALL hframe(Delt)
         !           update point values in previous tsb
         IF (VOlfrm > 0) CALL ptfram(VOlfrm)
         !           initialize the buffer
         CALL bufint(VOtsb, VOtfrm)

         !           write the initial frame
         IF (AMode/=3) THEN
            !             write all values
            CALL filtss(COmpr, NComps)
         ELSE
            !             write point values only
            n = 0
            DO j = 1, NComps
               IF (STkind(j) == 1) THEN
                  n = n + 1
                  off(n) = OFfset(j)
               END IF
            END DO
            IF (n <= 0) THEN
               VOtfrm = VOtfrm + TOtcom
               FRmtim = FRmtim + DEltat
            ELSE
               CALL replc(off, n)
            END IF
         END IF
      END IF

      IF (Delt < DEltat) CALL xvinit(NComps, FIle, FRmtim, MEssu, STtran, TYrend, YEar, MSgfl, &
            TEstfg, KNt, XVar)
   END IF

   !     initialize xold from first column of pad

   DO j = 1, NComps
      XOld(j) = PAd(VOpadr(j) + 1)
   END DO

   IF (Delt == DEltat) THEN
      TXvar = INpstr
      DO i = 2, Width
         DO j = 1, NComps
            XNew(j) = PAd(VOpadr(j) + i)
         END DO
         CALL tfune
         IF (LTrnfg == 1) CALL ltran(NComps, A, B, XVar)
         TXvar = TXvar + DEltat
         CALL filtss(COmpr, NComps)
         DO j = 1, NComps
            XOld(j) = XNew(j)
         END DO
      END DO
   ELSE IF (Delt <= DEltat) THEN
      !         delt < deltat
      !         nrem is never zero here

      !         initialize xvar
      DO i = 1, NComps
         XVar(i) = PVar(i)
      END DO

      !         note that txvar in this section gives time at which next
      !         frame will be written whereas in the other two cases
      !         (equality and disaggregation) txvar gives the time at
      !         which the last frame was written.

      TXvar = INpstr + NRem * Delt
      TXold = INpstr
      inptim = INpstr
      RAtio = DEltat / Delt
      i4 = RAtio
      RRatio = float(i4)
      DO i = 2, Width
         DO j = 1, NComps
            XNew(j) = PAd(VOpadr(j) + i)
         END DO
         inptim = inptim + Delt
         TXnew = inptim
         CALL tfunl(TXvar)
         NRem = NRem - 1
         IF (NRem == 0) THEN
            NRem = RAtio
            !             check for zero/undefined frames
            !             set flags for zero/undefined
            ZFlag = 1
            UFlag = 1
            DO j = 1, NComps
               xv = XVar(j)
               IF ((abs(xv)) > 0.0) ZFlag = 0
               IF (xv > -1.0E15) UFlag = 0
            END DO
            IF (LTrnfg == 1) CALL ltran(NComps, A, B, XVar)
            CALL filtss(COmpr, NComps)
            TXvar = TXvar + DEltat
            CALL xvinit(NComps, FIle, FRmtim, MEssu, STtran, TYrend, YEar, MSgfl, TEstfg, KNt, &
                  XVar)
         END IF
         DO j = 1, NComps
            XOld(j) = XNew(j)
         END DO
         TXold = TXnew
      END DO
      !         save xvar
      DO i = 1, NComps
         PVar(i) = XVar(i)
      END DO
   ELSE
      TXold = INpstr
      RAtio = Delt / DEltat
      i4 = RAtio
      RRatio = float(i4)
      inptim = INpstr
      TXvar = INpstr
      DO i = 2, Width
         DO j = 1, NComps
            XNew(j) = PAd(VOpadr(j) + i)
         END DO
         inptim = inptim + Delt
         TXnew = inptim
         DO j = 1, RAtio
            TXvar = TXvar + DEltat
            CALL tfung(TXvar, Delt)
            IF (LTrnfg == 1) CALL ltran(NComps, A, B, XVar)
            CALL filtss(COmpr, NComps)
         END DO
         DO j = 1, NComps
            XOld(j) = XNew(j)
         END DO
         TXold = TXnew
      END DO
   END IF

   IF (Lstcal == 1) THEN
      !       last call
      IF (iabs(TGap) > 0) THEN
         !         set flags describing contents of xvar
         IF ((abs(GApval)) > 0.0) THEN
            ZFlag = 0
            UFlag = 1
         ELSE
            ZFlag = 1
            UFlag = 0
         END IF
         DO j = 1, TOtcom
            XVar(j) = GApval
         END DO

         comprs = COmpr
         IF (COmpr == 1 .AND. TGap < 0) comprs = 2

         !         adjust txvar for aggregation case
         IF (Delt < DEltat) TXvar = TXvar - DEltat
         ilim = iabs(TGap)
         DO i = 1, ilim
            TXvar = TXvar + DEltat
            CALL filtss(comprs, TOtcom)
         END DO
      END IF
   END IF
   !     write out the buffer/extension if needed
   IF (BMtflg == 0) CALL wfbuff

END SUBROUTINE puttss


!     4.3.1.3.1

SUBROUTINE replc(Off, Nts)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         deltat, &
         totcom, &
         tendr, &
         votsb, &
         votfrm, &
         bcwbti, &
         year, &
         tyrend, &
         frmtim, &
         tlast, &
         xvar, &
         msgfl, &
         messu, &
         knt, &
         bmtflg, &
         bcw
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Store values for replace access mode.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(20) :: Off
   INTEGER, INTENT(IN) :: Nts

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OFF    - ???
   !     NTS    - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bcwadr, sclu, sgrp
   INTEGER, DIMENSION(5) :: datim

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, gtword, omsg, omstd, omsti, rget, rinit, rput

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 235
   IF (BMtflg == 1) THEN
      !       program bug.  invalid buffer state.
      sgrp = 22
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF

   CALL rput(Nts, Off, XVar, VOtfrm)

   VOtfrm = VOtfrm + TOtcom

   !     check for end of a tsb not at end of run

   IF (FRmtim/=TLast) THEN

      FRmtim = FRmtim + DEltat
   ELSE IF (FRmtim/=TEndr) THEN
      !         end of tsb -- get next bcw

      VOtsb = VOtfrm

      CALL rget(VOtsb, BCw)
      IF (BCw < 0) THEN
         !           end of year
         BCw = iabs(BCw)
         bcwadr = BCw + 1
         CALL gtword(bcwadr, BCw)
         !           use gtword because the next year could be more than one
         !            tss record distant from trcno

         IF (YEar/=BCwbti) THEN
            !             program bug
            !             year not= value of year obtained in dataset
            sgrp = 11
            CALL fdatim(FRmtim, YEar, TYrend, datim)
            CALL omstd(datim)
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
         END IF

         VOtsb = bcwadr
         CALL rget(VOtsb, BCw)

         CALL rinit

      ELSE IF (BCw <= 0) THEN

         !             bcw = 0 -- end of chronological data
         !             error
         !             end of chronological data encountered
         !             before end of run
         sgrp = 12
         CALL fdatim(FRmtim, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)

         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      ELSE
         !             new tsb

         CALL rinit
      END IF
   END IF

END SUBROUTINE replc


!     4.3.1.01

SUBROUTINE rget(Vo, Word)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         lrec, &
         year, &
         tyrend, &
         frmtim, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         tssfl, &
         reclt, &
         trcno, &
         vobuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get a word from the dataset at vo.  word should be in current
   !      buffer or in the tss record after the tss record in the buffer.
   !     Used for replace access.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Vo
   INTEGER, INTENT(OUT) :: Word

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VO     - ???
   !     WORD   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: adr, sclu, sgrp, wordi
   INTEGER, DIMENSION(5) :: datim
   REAL :: wordr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(wordi, wordr)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, omsg, omstd, omsti, rbuff, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 235
   adr = Vo - VObuff + 1
   IF (adr < 1) THEN
      !       program bug
      !       buffer underflow
      sgrp = 4
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF

   IF (adr > REclt) THEN
      CALL wbuff(TRcno, REclt, TSsfl, TBuff)

      TRcno = TRcno + 1
      IF (TRcno > LRec) THEN
         !         program bug
         !         dataset overflow
         sgrp = 5
         CALL fdatim(FRmtim, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF

      CALL rbuff(TRcno, REclt, TSsfl, TBuff)

      VObuff = VObuff + REclt
      adr = adr - REclt
   END IF

   IF (adr > REclt) THEN
      !       program bug
      !       buffer overflow
      sgrp = 6
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF

   wordr = TBuff(adr)
   Word = wordi

END SUBROUTINE rget


!     4.3.1.3.1.2

SUBROUTINE rinit
   USE hspf_tss_scratch_state, ONLY: &
         ncomps, &
         file, &
         deltat, &
         totcom, &
         votsb, &
         votfrm, &
         bcwbti, &
         bcwnov, &
         year, &
         tyrend, &
         frmtim, &
         tzero, &
         tlast, &
         offset, &
         xvar, &
         msgfl, &
         messu, &
         knt, &
         bcw
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Initialize a tsb for replace processing.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER :: sclu, sgrp, wordi

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL bcwspl, fdatim, omsg, omstd, omsti, rput

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 235
   wordi = BCw
   CALL bcwspl(wordi, BCwbti, BCwnov)
   IF (BCwbti/=1) THEN
      !       error
      !       invalid time series block encountered during
      !       replace access. block must be type uncompressed.
      sgrp = 7
      CALL fdatim(FRmtim, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
   END IF

   TZero = TLast
   TLast = TZero + (BCwnov - 1) * DEltat
   FRmtim = TZero
   VOtfrm = VOtsb + 1

   !     write the initial frame

   CALL rput(NComps, OFfset, XVar, VOtfrm)

   VOtfrm = VOtfrm + TOtcom
   FRmtim = FRmtim + DEltat

END SUBROUTINE rinit


!     4.3.1.02

SUBROUTINE rput(N, Off, Val, Vo)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         lrec, &
         year, &
         tyrend, &
         frmtim, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         tssfl, &
         reclt, &
         trcno, &
         vobuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Put n values in val into the buffer at offsets in off from
   !     virtual origin in vo.  write and read records as needed, but
   !     no backtracking allowed.  advancement must be one record at a
   !     time.  offsets must be in ascending order in off.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: N
   INTEGER, INTENT(IN), DIMENSION(20) :: Off
   REAL, INTENT(IN), DIMENSION(20) :: Val
   INTEGER, INTENT(IN) :: Vo

   !  + + + ARGUMENT DEFINITIONS + + +
   !     N      - ???
   !     OFF    - ???
   !     VAL    - ???
   !     VO     - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: adr, i, sclu, sgrp
   INTEGER, DIMENSION(5) :: datim

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, omsg, omstd, omsti, rbuff, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 235
   DO i = 1, N
      adr = Vo - VObuff + Off(i)

      IF (adr < 1) THEN
         !         program bug
         !         buffer underflow
         sgrp = 8
         CALL fdatim(FRmtim, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF

      IF (adr > REclt) THEN

         CALL wbuff(TRcno, REclt, TSsfl, TBuff)
         TRcno = TRcno + 1
         IF (TRcno > LRec) THEN
            !           error
            !           dataset overflow
            sgrp = 9
            CALL fdatim(FRmtim, YEar, TYrend, datim)
            CALL omstd(datim)
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
         END IF
         CALL rbuff(TRcno, REclt, TSsfl, TBuff)
         VObuff = VObuff + REclt
         adr = adr - REclt
      END IF

      IF (adr > REclt) THEN
         !         program bug
         !         buffer overflow
         sgrp = 10
         CALL fdatim(FRmtim, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF

      TBuff(adr) = Val(i)

   END DO

END SUBROUTINE rput


!     4.3.1.3.5

SUBROUTINE squish(Cnt, Bti)
   USE hspf_tss_scratch_state, ONLY: &
         deltat, &
         totcom, &
         votsb, &
         volfrm, &
         votfrm, &
         bcwbti, &
         bcwnov, &
         frmtim, &
         tzero, &
         badr, &
         cwf, &
         forflg, &
         extf, &
         reclt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compress an uncompressed tsb.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnt
   INTEGER, INTENT(IN) :: Bti

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CNT    - ???
   !     BTI    - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: n, time, vo, wordi
   INTEGER, DIMENSION(20) :: off
   REAL, DIMENSION(20) :: wordr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(wordi, wordr(1))

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: bcwcal

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ptval

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     find time and vo of the first compressible frame in the
   !      current series of uncompressed values.

   time = FRmtim - Cnt * DEltat
   vo = VOtfrm - Cnt * TOtcom

   IF (time/=TZero) THEN

      !       terminate current tsb and initiate a bti compressed tsb

      BCwnov = BCwnov - Cnt + 1
      BAdr = BAdr - (Cnt - 1) * TOtcom
      IF (BAdr <= REclt) EXtf = 0
      CWf = 1
      off(1) = 0
      FOrflg = 0
      n = 1
      wordi = bcwcal(BCwbti, BCwnov)

      CALL ptval(n, off, wordr, VOtsb)

      wordi = BCwnov
      TZero = TZero + (wordi - 1) * DEltat
      VOtsb = vo + TOtcom
      VOtfrm = VOtsb + 1
      VOlfrm = vo
      BCwbti = Bti
      BCwnov = Cnt
   ELSE

      !       reset existing tsb to be of type bti compressed

      BCwbti = Bti
      BCwnov = Cnt
      VOtfrm = VOtsb + 1
      VOlfrm = VOtsb - TOtcom
      wordi = Cnt
      BAdr = BAdr - wordi * TOtcom

      IF (BAdr <= REclt) EXtf = 0
   END IF

END SUBROUTINE squish


!     4.3.1.3.3.2

SUBROUTINE updlab(Bcw, Reclt, Frec, Tssfl, Year)
   USE hspf_scratch_ctslx, ONLY: baseyr, &
         keys, &
         lastyr, &
         tbuff, &
         vofrwd, &
         voyear
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Label data structure declared overlaid on tbuff.
   !     update keying information in dataset label.
   !     bring label into buffer.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Bcw
   INTEGER, INTENT(IN) :: Reclt
   INTEGER, INTENT(IN) :: Frec
   INTEGER, INTENT(IN) :: Tssfl
   INTEGER, INTENT(IN) :: Year

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BCW    - ???
   !     RECLT  - record length of the time series store
   !     FREC   - ???
   !     TSSFL  - fortran unit number of time series store file
   !     YEAR   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rbuff, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL rbuff(Frec, Reclt, Tssfl, TBuff)

   KEys(Year - BAseyr) = VOyear

   IF (Year > LAstyr) LAstyr = Year

   VOfrwd = iabs(Bcw)
   VOyear = VOfrwd

   CALL wbuff(Frec, Reclt, Tssfl, TBuff)

END SUBROUTINE updlab


!     4.3.1.5

SUBROUTINE wfbuff
   USE hspf_tss_scratch_state, ONLY: &
         amode, &
         file, &
         lrec, &
         year, &
         tyrend, &
         frmtim, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         tssfl, &
         badr, &
         blen, &
         reclt, &
         trcno
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Write final buffer/extension

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER :: sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, mext, omsg, omstd, omsti, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 235
   CALL wbuff(TRcno, REclt, TSsfl, TBuff)
   IF (AMode/=3) THEN
      !       check on extension
      CALL mext(REclt, BLen, BAdr, TBuff)
      IF (BAdr > 0) THEN
         TRcno = TRcno + 1
         IF (TRcno > LRec) THEN
            sgrp = 23
            CALL fdatim(FRmtim, YEar, TYrend, datim)
            CALL omstd(datim)
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
         END IF
         CALL wbuff(TRcno, REclt, TSsfl, TBuff)
      END IF
   END IF

END SUBROUTINE wfbuff


!     4.3.1.3.2

SUBROUTINE xvexp(Ncomps, Totcom, Gapval, Xvar, Offset)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Expand xvar so that all totcom components have proper values
   !     in xvar.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ncomps
   INTEGER, INTENT(IN) :: Totcom
   REAL, INTENT(IN) :: Gapval
   REAL, INTENT(INOUT), DIMENSION(20) :: Xvar
   INTEGER, INTENT(IN), DIMENSION(20) :: Offset

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NCOMPS - ???
   !     TOTCOM - ???
   !     GAPVAL - ???
   !     XVAR   - ???
   !     OFFSET - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set unused portion to user selected value.

   i1 = Ncomps + 1
   DO i = i1, Totcom
      Xvar(i) = Gapval
   END DO

   DO i1 = 1, Ncomps
      i = Ncomps + 1 - i1
      IF (Offset(i)/=i) THEN
         Xvar(Offset(i)) = Xvar(i)
         Xvar(i) = Gapval
      END IF

   END DO

END SUBROUTINE xvexp


!     4.3.1.3.4

SUBROUTINE xvput
   USE hspf_tss_scratch_state, ONLY: deltat, &
         totcom, &
         volfrm, &
         votfrm, &
         bcwnov, &
         frmtim, &
         tlast, &
         xvar, &
         cwf, &
         forflg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Place xvar in the current tsb and update control values.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(20) :: off

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ptval

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CWf = 0
   off(1) = 0
   FOrflg = 0

   CALL ptval(TOtcom, off, XVar, VOtfrm)

   BCwnov = BCwnov + 1
   FRmtim = FRmtim + DEltat
   VOlfrm = VOtfrm
   VOtfrm = VOtfrm + TOtcom
   TLast = TLast + DEltat

END SUBROUTINE xvput
