SUBROUTINE adjlab(Yr)
   USE hspf_crintp_storage, ONLY: &
         amode => crinv4_amode, &
         baseyr => crinv4_baseyr, &
         frec => crinv4_frec, &
         keys => crinv4_keys, &
         lastyr => crinv4_lastyr, &
         lblsz => crinv4_lblsz, &
         reclt => crinv4_reclt, &
         tbuff => crinv4_tbuff, &
         tssfl => crinv4_tssfl, &
         vofrwd => crinv4_vofrwd, &
         voyear => crinv4_voyear
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Adjust label of dataset as needed and transfer the
   !      updated label to the tss

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Yr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YR     - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, istart

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rbuff, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Input label-it may have been overwritten in tbuff
   !     By previous operations.

   CALL rbuff(FRec, REclt, TSsfl, TBuff)
   IF (AMode/=1) THEN
      VOyear = VOfrwd
   ELSE
      IF (KEys(Yr - BAseyr)/=0) THEN
         !         add used to place data within pre-existing data
         VOyear = KEys(Yr - BAseyr)
      ELSE IF (Yr >= LAstyr) THEN
         !           add used to place data immediately after last year
         !           of data
         VOyear = VOfrwd
      ELSE
         !           add used to place data before any pre-existing data in
         !           the dataset. initialize as if dataset were empty
         LAstyr = 0
         VOyear = LBlsz
      END IF
      !       erase keys information for overwritten pre-existing data
      istart = Yr - BAseyr + 1
      IF (istart > 100) istart = 100
      DO i = istart, 100
         KEys(i) = 0
      END DO
   END IF

   !     write updated label to tss
   CALL wbuff(FRec, REclt, TSsfl, TBuff)

END SUBROUTINE adjlab


!     3.5.8.2.3.2

SUBROUTINE adjtsb(Stime, Sint, Delt)
   USE hspf_crintp_storage, ONLY: &
         amode => crinv4_amode, &
         bcwbti => crinv4_bcwbti, &
         deltat => crinv4_deltat, &
         ecount => crinv4_ecount, &
         file => crinv4_file, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         ratio => crinv4_ratio
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Adjust existing tsb to be ready for writing from puttss.
   !     the tss record containing the bcw for the tsb is assumed
   !     to be in tbuff as left by fitsb.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stime
   INTEGER, INTENT(IN) :: Sint
   INTEGER, INTENT(IN) :: Delt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIME  - ???
   !     SINT   - ???
   !     DELT   - simulation time interval in minutes

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL aicomp, aiunc, omsg, omsti, rpunc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 216
   !     compute time step ratio.  ratio = 0 if deltat < delt
   RAtio = DEltat / Delt
   IF (AMode/=3) THEN
      SELECT CASE (BCwbti)
      CASE (1)
      CASE (2)
         CALL aicomp(Stime, Sint, Delt)
         RETURN
      CASE (3)
         CALL aicomp(Stime, Sint, Delt)
         RETURN
      CASE (4)
         !           program bug
         !           linear variation bti encountered when such bti's
         !           are not yet supported
         sgrp = 137
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         RETURN
      END SELECT
      CALL aiunc(Stime, Sint, Delt)
   ELSE
      CALL rpunc(Stime, Sint, Delt)
   END IF

END SUBROUTINE adjtsb


!     3.5.8.2.3.2.3

SUBROUTINE aicomp(Stime, Sint, Delt)
   USE hspf_crintp_storage, ONLY: &
         bcwbti => crinv4_bcwbti, &
         bcwnov => crinv4_bcwnov, &
         bmtflg => crinv4_bmtflg, &
         cwf => crinv4_cwf, &
         deltat => crinv4_deltat, &
         ecount => crinv4_ecount, &
         file => crinv4_file, &
         forflg => crinv4_forflg, &
         frmtim => crinv4_frmtim, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         nrem => crinv4_nrem, &
         ratio => crinv4_ratio, &
         reclt => crinv4_reclt, &
         tbuff => crinv4_tbuff, &
         tlast => crinv4_tlast, &
         totcom => crinv4_totcom, &
         trcno => crinv4_trcno, &
         tssfl => crinv4_tssfl, &
         tzero => crinv4_tzero, &
         vobuff => crinv4_vobuff, &
         volfrm => crinv4_volfrm, &
         votfrm => crinv4_votfrm, &
         votsb => crinv4_votsb, &
         ws => crinv4_ws
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Adjust existing compressed tsb for add access
   !     Needs 22 real words of workspace in common

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stime
   INTEGER, INTENT(IN) :: Sint
   INTEGER, INTENT(IN) :: Delt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIME  - ???
   !     SINT   - ???
   !     DELT   - simulation time interval in minutes

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dummy, wordr
   INTEGER :: i, n, rem, sclu, sgrp, vo, wordi
   INTEGER, DIMENSION(1) :: off

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(wordr, wordi)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: bcwcal

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti, pval, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 216
   IF (Stime/=TZero) THEN
      n = (Stime - TZero) / DEltat
      rem = (Stime - TZero) - n * DEltat
      NRem = RAtio - rem / Delt
      !       set workspace to zero or undefined
      IF (BCwbti/=2) THEN
         dummy = -1.0E30
      ELSE
         dummy = 0
      END IF
      DO i = 1, TOtcom
         WS(i + 1) = dummy
      END DO
      IF (rem/=0) THEN
         !         starting point between points stored in the tsb
         VOlfrm = 0
         BCwnov = n + 1
         CWf = 1
         off(1) = 0
         n = TOtcom + 1
         IF (BCwnov/=1) THEN
            !           revise the tsb and initiate a new uncompressed tsb.
            !            the last frame of the current tsb and the first frame
            !            of the new tsb are zero or undefined

            wordi = bcwcal(BCwbti, BCwnov)
            WS(1) = wordr
            FOrflg = 0
            CALL pval(n, off, WS, VOtsb)
            BCwbti = 1
            BCwnov = 1
            VOtsb = VOtsb + TOtcom + 1
            VOtfrm = VOtsb + TOtcom + 1
            wordi = bcwcal(BCwbti, BCwnov)
            WS(1) = wordr
            FOrflg = 1
            CALL pval(n, off, WS, VOtsb)
         ELSE
            !           restart tsb as uncompressed-first frame is zero or
            !            undefined
            BCwbti = 1
            wordi = bcwcal(BCwbti, BCwnov)
            WS(1) = wordr
            FOrflg = 1
            VOtfrm = VOtsb + TOtcom + 1
            CALL pval(n, off, WS, VOtsb)
         END IF
         TZero = Sint - DEltat
         TLast = TZero
         FRmtim = Sint
      ELSE
         !         starting point at a point represented in tsb,
         !         but not initial nor final point
         !         revise tsb and initiate a new tsb
         BCwnov = n + 1
         VOlfrm = VOtsb + 1
         vo = VOtsb
         wordi = bcwcal(BCwbti, BCwnov)
         WS(1) = wordr
         !         develop new bcw
         BCwbti = 1
         BCwnov = 0
         VOtsb = VOtsb + TOtcom + 1
         VOtfrm = VOtsb + 1
         TZero = Sint - DEltat
         IF (TZero/=Stime) THEN
            !           program bug
            sgrp = 136
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
         TLast = TZero - DEltat
         FRmtim = Stime
         wordi = bcwcal(BCwbti, BCwnov)
         WS(TOtcom + 2) = wordr
         n = TOtcom + 2
         off(1) = 0
         CWf = 1
         FOrflg = 1
         CALL pval(n, off, WS, vo)
      END IF
   ELSE
      !       starting time at initial point of tsb
      !       restart tsb as uncompressed
      NRem = RAtio
      BCwbti = 1
      BCwnov = 0
      VOtfrm = VOtsb + 1
      TLast = TZero - DEltat
      FRmtim = Stime
      wordi = bcwcal(BCwbti, BCwnov)
      TBuff(VOtsb - VObuff + 1) = wordr
      CALL wbuff(TRcno, REclt, TSsfl, TBuff)
      BMtflg = 1
   END IF

END SUBROUTINE aicomp


!     3.5.8.2.3.2.2

SUBROUTINE aiunc(Stime, Sint, Delt)
   USE hspf_crintp_storage, ONLY: &
         bcwbti => crinv4_bcwbti, &
         bcwnov => crinv4_bcwnov, &
         bmtflg => crinv4_bmtflg, &
         cwf => crinv4_cwf, &
         deltat => crinv4_deltat, &
         ecount => crinv4_ecount, &
         file => crinv4_file, &
         forflg => crinv4_forflg, &
         frmtim => crinv4_frmtim, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         nrem => crinv4_nrem, &
         ratio => crinv4_ratio, &
         reclt => crinv4_reclt, &
         tbuff => crinv4_tbuff, &
         tlast => crinv4_tlast, &
         totcom => crinv4_totcom, &
         trcno => crinv4_trcno, &
         tssfl => crinv4_tssfl, &
         tzero => crinv4_tzero, &
         vobuff => crinv4_vobuff, &
         volfrm => crinv4_volfrm, &
         votfrm => crinv4_votfrm, &
         votsb => crinv4_votsb, &
         ws => crinv4_ws
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Adjust existing uncompressed tsb for add access mode
   !     Needs 21 real words of workspace in common

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stime
   INTEGER, INTENT(IN) :: Sint
   INTEGER, INTENT(IN) :: Delt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIME  - ???
   !     SINT   - ???
   !     DELT   - simulation time interval in minutes

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: adr, adrbcw, i, n, rem, sclu, sgrp, wordi
   INTEGER, DIMENSION(1) :: off
   REAL :: wordr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(wordr, wordi)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: bcwcal

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gword, omsg, omsti, pval, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 216
   IF (Stime/=TZero) THEN
      n = (Stime - TZero) / DEltat
      rem = (Stime - TZero) - n * DEltat
      NRem = RAtio - rem / Delt
      IF (rem/=0) THEN
         !         starting time not at any point stored in tsb
         VOlfrm = 0
         BCwnov = n + 1
         IF (BCwnov/=1) THEN
            !           revise current tsb and create a new tsb
            wordi = bcwcal(BCwbti, BCwnov)
            TBuff(VOtsb - VObuff + 1) = wordr
            CALL wbuff(TRcno, REclt, TSsfl, TBuff)
            BMtflg = 1
            !           read last frame of the revised tsb
            VOtfrm = VOtsb + 1 + n * TOtcom
            DO i = 1, TOtcom
               adr = VOtfrm + i
               CALL gword(adr, WS(i + 1))
            END DO
            VOtsb = VOtsb + BCwnov * TOtcom + 1
            BCwnov = 1
            BCwbti = 1
            wordi = bcwcal(BCwbti, BCwnov)
            WS(1) = wordr
            VOtfrm = VOtsb + 1 + TOtcom
            adrbcw = VOtsb + 1
            !           make sure correct record is in buffer
            CALL gword(adrbcw, wordr)
            CWf = 1
            FOrflg = 1
            n = TOtcom + 1
            off(1) = 0
            CALL pval(n, off, WS, VOtsb)
         ELSE
            !           revise current tsb
            VOtfrm = VOtsb + 1 + TOtcom
            wordi = bcwcal(BCwbti, BCwnov)
            TBuff(VOtsb - VObuff + 1) = wordr
            CALL wbuff(TRcno, REclt, TSsfl, TBuff)
            BMtflg = 1
         END IF
         TZero = Sint - DEltat
         TLast = TZero
         FRmtim = Sint
      ELSE
         !         starting time at a point stored in tsb
         !         but not initial nor last point
         !         revise tsb and initiate new tsb
         BCwnov = n + 1
         wordi = bcwcal(BCwbti, BCwnov)
         TBuff(VOtsb - VObuff + 1) = wordr
         CALL wbuff(TRcno, REclt, TSsfl, TBuff)
         BMtflg = 1
         !         set up new bcw
         VOtsb = VOtsb + BCwnov * TOtcom + 1
         BCwbti = 1
         BCwnov = 0
         VOtfrm = VOtsb + 1
         VOlfrm = VOtsb - TOtcom
         TZero = Sint - DEltat
         IF (TZero/=Stime) THEN
            !           program bug
            !           timing error : stime not= tzero
            sgrp = 135
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
         TLast = TZero - DEltat
         FRmtim = Stime
         adrbcw = VOtsb + 1
         !         make sure correct record is in buffer
         CALL gword(adrbcw, wordr)
         wordi = bcwcal(BCwbti, BCwnov)
         TBuff(adrbcw - VObuff) = wordr
         CALL wbuff(TRcno, REclt, TSsfl, TBuff)
         BMtflg = 1
      END IF
   ELSE
      !       starting time is at initial point of tsb
      !       restart tsb
      NRem = RAtio
      BCwnov = 0
      VOtfrm = VOtsb + 1
      FRmtim = Stime
      TLast = TZero - DEltat
      !       write the bcw for the tsb
      wordi = bcwcal(BCwbti, BCwnov)
      TBuff(VOtsb - VObuff + 1) = wordr
      CALL wbuff(TRcno, REclt, TSsfl, TBuff)
      BMtflg = 1
   END IF

END SUBROUTINE aiunc


!     3.5.1.1

SUBROUTINE chktss(Tssfl, Messu, Msgfl, Ecount, Tdfrec, Tdds, Totds, Reclt, Tdsize)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read tss descriptor from first record of the tss, check validity
   !     and return selected descriptor values

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tssfl
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(OUT) :: Tdfrec
   INTEGER, INTENT(OUT) :: Tdds
   INTEGER, INTENT(OUT) :: Totds
   INTEGER, INTENT(OUT) :: Reclt
   INTEGER, INTENT(OUT) :: Tdsize

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TSSFL  - fortran unit number of time series store file
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     ECOUNT - count(s) of specific errors
   !     TDFREC - ???
   !     TDDS   - ???
   !     TOTDS  - ???
   !     RECLT  - record length of the time series store
   !     TDSIZE - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(11) :: rec
   INTEGER :: sclu, sgrp, tsstyp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 216
   READ(Tssfl, REC=1) rec
   Tdfrec = rec(2)
   Tdds = rec(5)
   Totds = rec(6)
   Reclt = rec(8)
   Tdsize = rec(10)
   tsstyp = rec(11)

   !     check validity of tss
   IF (tsstyp/=1) THEN
      !       error-incompatible tss-run must terminate at this point
      sgrp = 74
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

END SUBROUTINE chktss


!     3.5.2.2.1.1

FUNCTION dschk(Messu, Msgfl, Tssfl, Dsn)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv3_ecount, &
         outlev => crinv3_outlev, &
         reclt => crinv3_reclt, &
         tbuff => crinv3_tbuff, &
         tdds => crinv3_tdds, &
         tdfrec => crinv3_tdfrec, &
         tdsize => crinv3_tdsize, &
         totds => crinv3_totds
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check validity of the tss dataset and input the label if valid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Messu
   INTEGER :: Msgfl
   INTEGER :: Tssfl
   INTEGER :: Dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     TSSFL  - fortran unit number of time series store file
   !     DSN    - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3  + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addrt, dsfrlo, i, rec, rect, sclu, sgrp, vo, vobuff
   INTEGER, DIMENSION(2) :: ds
   REAL :: rdsec, rfrec

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(rfrec, dsfrlo), (rdsec, ds(1))

   !  + + + FUNCTIONS + + +
   INTEGER :: dschk

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti, rbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 216
   IF (OUtlev > 7) WRITE(Messu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(1X, "BEGIN CHECKING DATASET VALIDITY")

   IF (Dsn <= 0 .OR. Dsn > TOtds) THEN
      dschk = 0
      !       error-dataset number outside valid range for this tss.
      sgrp = 89
      CALL omsti(Dsn)
      CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
   ELSE IF (Dsn == TDds) THEN

      dschk = 0
      !         error-time series dataset reference made to the
      !          tss directory dataset.
      sgrp = 88
      CALL omsti(Dsn)
      CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
   ELSE
      !         dataset number is valid-see if dataset exists in tss
      !         compute address of the dataset entry in the tss
      !          directory.
      vo = (Dsn - 1) * TDsize
      rec = TDfrec + vo / REclt
      CALL rbuff(rec, REclt, Tssfl, TBuff)
      vobuff = REclt * (rec - TDfrec)
      !         special overlays needed here-must read in part of directory
      !         from next record if needed
      i = vo - vobuff + 3
      IF (i >= REclt) THEN
         rect = rec + 1
         addrt = REclt + 1
         CALL rbuff(rect, TDsize, Tssfl, TBuff(addrt))
      END IF

      rfrec = TBuff(vo - vobuff + 3)
      rdsec = TBuff(vo - vobuff + 1)

      IF (dsfrlo <= 0) THEN
         !           dataset does not exist.

         dschk = 0
      ELSE
         !           dataset exists
         IF (Dsn/=ds(1)) THEN
            !             program bug-error in tss directory number.
            sgrp = 87
            CALL omsti(Dsn)
            CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
         END IF

         dschk = 1

         !           input the label.

         CALL rbuff(dsfrlo, REclt, Tssfl, TBuff)
      END IF
   END IF

   IF (OUtlev > 7) WRITE(Messu, 99002)
   99002 FORMAT(1X, "END CHECKING DATASET VALIDITY")

END FUNCTION dschk


!     3.5.8.2.2.1

SUBROUTINE fitsb(Voyr, Sint)
   USE hspf_crintp_storage, ONLY: &
         bcw => crinv4_bcw, &
         bcwbti => crinv4_bcwbti, &
         bcwnov => crinv4_bcwnov, &
         deltat => crinv4_deltat, &
         ecount => crinv4_ecount, &
         file => crinv4_file, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         tlast => crinv4_tlast, &
         totcom => crinv4_totcom, &
         tzero => crinv4_tzero, &
         votsb => crinv4_votsb
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Find the tsb which contains the interval given by
   !     sint.  the virtual origin of the year is given by voyr
   !     Note that stime < tlast for the tsb found by this
   !     subroutine because sint > stime.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Voyr
   INTEGER, INTENT(IN) :: Sint

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VOYR   - ???
   !     SINT   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: adrbcw, dadr, sclu, sgrp, wordi
   REAL :: wordr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(wordr, wordi)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL bcwspl, gword, omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 216
   TLast = 0

   !     compute address of first bcw in the year
   adrbcw = Voyr + 2
   Loop_1_1: DO

      !     dountil(sint <=tlast or bcwnov <= 1)
      CALL gword(adrbcw, wordr)
      CALL bcwspl(wordi, BCwbti, BCwnov)

      IF (BCw < 0) THEN
         !         program bug
         !         end of year encountered when such encounter should
         !         be impossible
         sgrp = 132
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
      IF (BCw == 0) THEN
         !         program bug
         !         end of data encountered when such encounter should
         !         be impossible
         sgrp = 133
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF

      TZero = TLast
      TLast = TZero + (BCwnov - 1) * DEltat

      !       point to next bcw
      IF (BCwbti == 1) THEN
         dadr = TOtcom * BCwnov
      ELSE IF (BCwbti/=2 .AND. BCwbti/=3) THEN
         dadr = 2 * TOtcom
      ELSE
         dadr = TOtcom
      END IF

      VOtsb = adrbcw - 1
      adrbcw = adrbcw + dadr + 1
      IF (Sint <= TLast .OR. BCwnov <= 1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE fitsb


!     3.5.8.2.3.1

SUBROUTINE flfrm(Yr, Baseyr, Keys, Totcom, Vofrwd, Volfrm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Find virtual origin of previous years last frame,volfrm.  the
   !     previous year is known to exist.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Yr
   INTEGER, INTENT(IN) :: Baseyr
   INTEGER, INTENT(IN), DIMENSION(100) :: Keys
   INTEGER, INTENT(IN) :: Totcom
   INTEGER, INTENT(IN) :: Vofrwd
   INTEGER, INTENT(OUT) :: Volfrm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YR     - ???
   !     BASEYR - base year for the keying system
   !     KEYS   - ???
   !     TOTCOM - ???
   !     VOFRWD - ???
   !     VOLFRM - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, vocryr, vomin, vopyr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     find smallest key which excedes the previous years key.  if no
   !      such year exists then the frame is the last one in the
   !      dataset.

   vopyr = Keys(Yr - 1 - Baseyr)
   vomin = Vofrwd
   DO i = 1, 100
      vocryr = Keys(i)
      IF (vocryr > vopyr .AND. vocryr <= vomin) vomin = vocryr
   END DO
   Volfrm = vomin - Totcom - 1
END SUBROUTINE flfrm


!     3.5.8.2.3.5

SUBROUTINE fndgap(Endr, Deltat, Tgap)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute the number of intervals in any gap at end of
   !     a year

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Endr
   INTEGER, INTENT(IN) :: Deltat
   INTEGER, INTENT(OUT) :: Tgap

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ENDR   - ???
   !     DELTAT - time step in minutes for source/target
   !     TGAP   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: rend, yend
   INTEGER, DIMENSION(5) :: temp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL yroff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     compute minute for date time in endr

   CALL yroff(Endr, rend)

   !     compute minute of end of year

   temp(1) = Endr(1)
   temp(2) = 12
   temp(3) = 31
   temp(4) = 24
   temp(5) = 60
   CALL yroff(temp, yend)

   Tgap = (yend - rend + Deltat - 1) / Deltat

END SUBROUTINE fndgap


!     3.5.8.2.2

SUBROUTINE ginit(Start)
   USE hspf_crintp_storage, ONLY: &
         baseyr => crinv4_baseyr, &
         bcwbti => crinv4_bcwbti, &
         begyr => crinv4_begyr, &
         deltat => crinv4_deltat, &
         frmtim => crinv4_frmtim, &
         inpstr => crinv4_inpstr, &
         keys => crinv4_keys, &
         messu => crinv4_messu, &
         outlev => crinv4_outlev, &
         totcom => crinv4_totcom, &
         tzero => crinv4_tzero, &
         votfrm => crinv4_votfrm, &
         votsb => crinv4_votsb
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute control values for the instruction file
   !     for tsget for references to the tss.  no changes
   !     are needed in the datasets.  the dataset label
   !     is assumed to be present in the common area.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Start

   !  + + + ARGUMENT DEFINITIONS + + +
   !     START  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sint, voyr
   INTEGER, DIMENSION(5) :: temp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL firint, fitsb, yroff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (OUtlev > 5) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(1X, "BEGIN COMPUTING CONTROL VALUES FOR TSGET")
   END IF

   !     find the time at end of the starting interval
   !      for the dataset.
   CALL firint(DEltat, Start, temp)
   CALL yroff(temp, sint)
   !     find the tsb which contains the first interval
   voyr = KEys(BEgyr - BAseyr)
   CALL fitsb(voyr, sint)
   !     tlast,tzero,bcwnov,bcwbti,votsb are defined by fitsb
   !     we know that tzero <= inpstr < tlast

   !     compute frmtim and votfrm.  frmtim should be the
   !      ceiling of inpstr using increments of deltat
   FRmtim = ((INpstr + DEltat - 1) / DEltat) * DEltat

   SELECT CASE (BCwbti)
   CASE (1)
   CASE (2)
      !         zero compressed
      VOtfrm = VOtsb + 1
      GOTO 100
   CASE (3)
      !         undefined compressed
      VOtfrm = VOtsb + 1
      GOTO 100
   CASE (4)
      !         linear variation
      VOtfrm = VOtsb + 1 + TOtcom
      GOTO 100
   END SELECT
   !         uncompressed tsb
   VOtfrm = VOtsb + 1 + ((FRmtim - TZero) / DEltat) * TOtcom
   100 IF (OUtlev > 6) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(1X, "END COMPUTING CONTROL VALUES FOR TSGET")
   END IF

END SUBROUTINE ginit


!     3.5.8.01

SUBROUTINE gword(Addr, Word)
   USE hspf_crintp_storage, ONLY: &
         badr => crinv4_badr, &
         bmtflg => crinv4_bmtflg, &
         ecount => crinv4_ecount, &
         endbuf => crinv4_endbuf, &
         file => crinv4_file, &
         frec => crinv4_frec, &
         lrec => crinv4_lrec, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         reclt => crinv4_reclt, &
         tbuff => crinv4_tbuff, &
         trcno => crinv4_trcno, &
         tssfl => crinv4_tssfl, &
         vobuff => crinv4_vobuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get a word from the tss dataset at the given address.
   !     current buffer must be valid and available for reuse
   !     This subroutine is closely related to gtword.
   !      any bugs detected here may be present there.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Addr
   REAL, INTENT(OUT) :: Word

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ADDR   - ???
   !     WORD   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: recno, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti, rbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 216
   IF (Addr < 1) THEN
      !       program bug
      !       buffer underflow
      sgrp = 130
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   recno = (Addr - 1) / REclt + FRec
   IF (recno > LRec) THEN
      !       error
      !       attempt to obtain data beyond upper limit of dataset
      sgrp = 131
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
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
   Word = TBuff(Addr - VObuff)

END SUBROUTINE gword


!     3.5.8.2.3.3

SUBROUTINE newyr(Yr, Pyr, Delt)
   USE hspf_crintp_storage, ONLY: &
         bcw => crinv4_bcw, &
         bcwbti => crinv4_bcwbti, &
         bcwnov => crinv4_bcwnov, &
         bmtflg => crinv4_bmtflg, &
         cwf => crinv4_cwf, &
         deltat => crinv4_deltat, &
         ecount => crinv4_ecount, &
         file => crinv4_file, &
         forflg => crinv4_forflg, &
         frmtim => crinv4_frmtim, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         nrem => crinv4_nrem, &
         reclt => crinv4_reclt, &
         tbuff => crinv4_tbuff, &
         tlast => crinv4_tlast, &
         totcom => crinv4_totcom, &
         trcno => crinv4_trcno, &
         tssfl => crinv4_tssfl, &
         tzero => crinv4_tzero, &
         vobuff => crinv4_vobuff, &
         vofrwd => crinv4_vofrwd, &
         volfrm => crinv4_volfrm, &
         votfrm => crinv4_votfrm, &
         votsb => crinv4_votsb
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Set up initial bcw's for a new year. keys is not updated until
   !     the end of the calendar year or the end of the run

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Yr
   INTEGER, INTENT(IN) :: Pyr
   INTEGER, INTENT(IN) :: Delt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YR     - ???
   !     PYR    - ???
   !     DELT   - simulation time interval in minutes

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- VERSION INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: adr, n, sclu, sgrp, vo, vofree, wordi
   INTEGER, DIMENSION(1) :: off
   INTEGER, DIMENSION(2) :: split
   REAL, DIMENSION(2) :: val
   REAL :: wordr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(wordr, wordi), (val(1), split(1))

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gword, omsg, omsti, pval, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 216
   !     wordr and wordi occupy the same space in the data structure,
   !      as do val(1) and split(1)

   !     save the value of vofrwd because call to gword destroys
   !       the contents of the buffer.
   vofree = VOfrwd
   IF (Pyr > 0) THEN
      !       update linking bcw in previous year
      vo = VOlfrm + TOtcom
      !       get linking bcw
      adr = vo + 1
      CALL gword(adr, wordr)
      BCw = wordi
      IF (BCw/=0) THEN
         !         program bug
         sgrp = 138
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
      wordi = -vofree
      TBuff(vo - VObuff + 1) = wordr
      CALL wbuff(TRcno, REclt, TSsfl, TBuff)
      BMtflg = 1
      TRcno = 0
   END IF

   !     set up the year word and the initial bcw for the new year
   !     tsb is initiated as uncompressed
   split(1) = Yr
   split(2) = 0
   BCwbti = 1
   BCwnov = 0
   VOtsb = vofree + 1
   VOtfrm = VOtsb + 1
   TZero = 0
   TLast = -DEltat
   FRmtim = TZero
   NRem = DEltat / Delt
   adr = vofree + 1
   !     make sure correct record is in buffer
   CALL gword(adr, wordr)
   CWf = 1
   FOrflg = 1
   off(1) = 0
   n = 2
   CALL pval(n, off, val, vofree)

END SUBROUTINE newyr


!     3.5.8.2.3

SUBROUTINE pinit(Start, Endr, Stime, Fmin, Delt)
   USE hspf_crintp_storage, ONLY: &
         amode => crinv4_amode, &
         baseyr => crinv4_baseyr, &
         compr => crinv4_compr, &
         deltat => crinv4_deltat, &
         ecount => crinv4_ecount, &
         file => crinv4_file, &
         gapcod => crinv4_gapcod, &
         gapval => crinv4_gapval, &
         keys => crinv4_keys, &
         lastyr => crinv4_lastyr, &
         lblsz => crinv4_lblsz, &
         lgap => crinv4_lgap, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         outlev => crinv4_outlev, &
         tgap => crinv4_tgap, &
         totcom => crinv4_totcom, &
         tzero => crinv4_tzero, &
         vofrwd => crinv4_vofrwd, &
         volfrm => crinv4_volfrm, &
         votsb => crinv4_votsb, &
         yearor => crinv4_yearor
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute control values for the instruction file for tsput
   !     for references to the tss and adjust the datasets in the tss
   !     so that they are consistent with the instruction file
   !     We assume that the entire dataset label, entire instruction and
   !     workspace are in common

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Start
   INTEGER, INTENT(IN), DIMENSION(5) :: Endr
   INTEGER, INTENT(IN) :: Stime
   INTEGER, INTENT(IN) :: Fmin
   INTEGER, INTENT(IN) :: Delt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     START  - ???
   !     ENDR   - ???
   !     STIME  - ???
   !     FMIN   - ???
   !     DELT   - simulation time interval in minutes

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: pyr, sclu, sgrp, sint, skipfg, voyr, yr
   INTEGER, DIMENSION(5) :: temp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL adjlab, adjtsb, firint, fitsb, flfrm, fndgap, newyr, omsg, omsti, yroff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 216
   skipfg = 0

   IF (OUtlev > 6) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(1X, "BEGIN COMPUTING CONTROL VALUES FOR TSPUT")
   END IF

   !     compute date/time and minute of the year for the starting interv
   !      in the dataset.  note that sint > stime at all times.
   CALL firint(DEltat, Start, temp)
   CALL yroff(temp, sint)
   !     establish year at end of run

   yr = temp(1)

   !     check for invalid access method
   IF (YEaror/=1) THEN
      IF (AMode == 1) THEN
         !         error
         !         attempt to use add access on a dataset in which data is not
         !         in chronological order
         sgrp = 125
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   ELSE IF (AMode == 1 .OR. AMode == 2) THEN
      IF (LAstyr > 0) THEN
         IF (yr > LAstyr + 1) THEN
            !             error
            !             gap of one or more years using add or insert for a data-
            !             set which requires data to be in chronological order
            sgrp = 124
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
            !             set flag to suppress a subsequent program bug message
            skipfg = 1
         END IF
      END IF
   END IF

   !     search for the starting interval in the dataset
   IF (yr <= BAseyr) THEN
      !       error
      !       starting year is earlier than first year permitted
      !       in the keying system
      sgrp = 126
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF
   pyr = yr - 1
   IF (pyr == BAseyr) THEN
      pyr = 0
   ELSE IF (KEys(pyr - BAseyr) == 0) THEN
      pyr = 0
   END IF
   voyr = KEys(yr - BAseyr)
   IF (voyr <= 0) THEN
      !       year does not exist in the dataset
      IF (AMode == 3) THEN
         !         error
         !         attempt to use replace for a year without data
         sgrp = 128
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
      LGap = (Stime + DEltat - 1) / DEltat
      IF (pyr > 0) THEN
         !         previous year exists
         CALL flfrm(yr, BAseyr, KEys, TOtcom, VOfrwd, VOlfrm)
         CALL newyr(yr, pyr, Delt)
      ELSE IF (LAstyr <= 0) THEN
         !           no data exists
         VOlfrm = 0
         CALL newyr(yr, pyr, Delt)
         !           some data exists
      ELSE IF (AMode/=2) THEN
         IF (yr < LAstyr) THEN
            !               add is being used to place data before any pre-
            !               existing data in the dataset. initialize as for
            !               an empty dataset
            VOfrwd = LBlsz
            VOlfrm = 0
            CALL newyr(yr, pyr, Delt)
            !               error - we should not be here at all. if yr= lastyr
            !               then keys(yr-baseyr) should be >0 and we should
            !               have taken a different path. if yr> lastyr then
            !               either data exists for the previous year or an
            !               error should be detected earlier. however that
            !               error does not stop processing so that we must add
            !               a flag to prevent spurious program bug reports
         ELSE IF (skipfg/=1) THEN
            !                 program bug or invalid dataset label - improper
            !                 branching
            sgrp = 129
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
      ELSE
         VOlfrm = 0
         CALL newyr(yr, pyr, Delt)
      END IF
   ELSE
      !       year exists in the dataset
      LGap = 0
      IF (AMode == 2) THEN
         !         error
         !         attempt to access dataset with insert for a year
         !         which already contains data
         sgrp = 127
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
      IF (Fmin/=1) THEN
         !         start time is not on a year boundary
         CALL fitsb(voyr, sint)
         IF (Stime/=TZero) THEN
            VOlfrm = 0
         ELSE
            !           compute address of preceding frame
            VOlfrm = VOtsb - TOtcom
         END IF
         CALL adjtsb(Stime, sint, Delt)
         !         start time is on year boundary
      ELSE IF (pyr <= 0) THEN
         !           previous year does not exist
         VOlfrm = 0
         CALL fitsb(voyr, sint)
         CALL adjtsb(Stime, sint, Delt)
      ELSE
         !           previous year exists in the dataset
         CALL flfrm(yr, BAseyr, KEys, TOtcom, VOfrwd, VOlfrm)
         CALL fitsb(voyr, sint)
         CALL adjtsb(Stime, sint, Delt)
      END IF
   END IF
   IF (AMode/=3) CALL adjlab(yr)
   IF (AMode/=3) THEN
      CALL fndgap(Endr, DEltat, TGap)
   ELSE
      TGap = 0
   END IF
   !     set nature of leading and trailing gaps
   IF (GApcod <= 0) THEN
      GApval = -1.0E30
   ELSE
      GApval = 0.0
   END IF
   IF (COmpr == 1) THEN
      IF (LGap > 0) THEN
         IF (iabs(GApcod) > 2) LGap = -LGap
      END IF
      IF (TGap > 0) THEN
         IF (iabs(GApcod) == 2 .OR. iabs(GApcod) == 4) TGap = -TGap
      END IF
   END IF
   IF (OUtlev > 6) THEN
      WRITE(MEssu, 99002)
      99002 FORMAT(1X, "END COMPUTING CONTROL VALUES FOR TSPUT")
   END IF

END SUBROUTINE pinit


!     3.5.2.2.1.2

SUBROUTINE promem(Messu, Msgfl, Mnum, Vomem, Sub, Nsub, Memnam, Mkind, Svolno, Outlev, Maxttb, &
      Nts, Ecount, Tabl, Tablr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process a member

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Mnum
   INTEGER, INTENT(IN) :: Vomem
   INTEGER, INTENT(IN) :: Sub
   INTEGER, INTENT(IN) :: Nsub
   CHARACTER(6), INTENT(IN), DIMENSION(20) :: Memnam
   INTEGER, INTENT(IN), DIMENSION(20) :: Mkind
   INTEGER, INTENT(IN) :: Svolno
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Maxttb
   INTEGER, INTENT(INOUT) :: Nts
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(10, Maxttb) :: Tabl
   REAL, INTENT(INOUT), DIMENSION(10, Maxttb) :: Tablr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     MNUM   - ???
   !     VOMEM  - ???
   !     SUB    - ???
   !     NSUB   - ???
   !     MEMNAM - ???
   !     MKIND  - ???
   !     SVOLNO - ???
   !     OUTLEV - run interpreter output level
   !     MAXTTB - ???
   !     NTS    - ???
   !     ECOUNT - count(s) of specific errors
   !     TABL   - ???
   !     TABLR  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, k, offs, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 216
   IF (Outlev > 7) WRITE(Messu, 99002)

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(" BEGIN PROCESSING MEMBER/MEMBERS")

   IF (Sub == 0) THEN
      !       all components implied
      DO i = 1, Nsub
         Nts = Nts + 1
         offs = Vomem + i
         READ(Memnam(Mnum), 99001)(Tabl(k, Nts), k = 1, 2)
         Tabl(3, Nts) = i
         Tabl(4, Nts) = 0
         Tabl(5, Nts) = offs
         Tabl(6, Nts) = Mkind(Mnum)
         Tablr(8, Nts) = 0.0
         Tablr(9, Nts) = 1.0

      END DO

      !       single subscript implied
   ELSE IF (Sub >= 1 .AND. Sub <= Nsub) THEN

      Nts = Nts + 1
      offs = Vomem + Sub
      READ(Memnam(Mnum), 99001)(Tabl(k, Nts), k = 1, 2)
      Tabl(3, Nts) = Sub
      Tabl(4, Nts) = 0
      Tabl(5, Nts) = offs
      Tabl(6, Nts) = Mkind(Mnum)
      Tablr(8, Nts) = 0.0
      Tablr(9, Nts) = 1.0
   ELSE
      !         error-member subscript out of range
      sgrp = 90
      CALL omsti(Svolno)
      CALL omsti(Sub)

      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

   IF (Outlev > 7) WRITE(Messu, 99003)
   99003 FORMAT(" END PROCESSING MEMBER/MEMBERS")

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a4, a2)

END SUBROUTINE promem


!     3.5.8.02

SUBROUTINE pval(N, Off, Val, Vo)
   USE hspf_crintp_storage, ONLY: &
         badr => crinv4_badr, &
         blen => crinv4_blen, &
         bmtflg => crinv4_bmtflg, &
         cwf => crinv4_cwf, &
         ecount => crinv4_ecount, &
         extf => crinv4_extf, &
         file => crinv4_file, &
         forflg => crinv4_forflg, &
         lrec => crinv4_lrec, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         reclt => crinv4_reclt, &
         tbuff => crinv4_tbuff, &
         trcno => crinv4_trcno, &
         tssfl => crinv4_tssfl, &
         vobuff => crinv4_vobuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Put one or more values into the buffer/extension and write
   !     to the tss as necessary

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: N
   INTEGER, INTENT(IN), DIMENSION(*) :: Off
   REAL, INTENT(IN), DIMENSION(*) :: Val
   INTEGER, INTENT(IN) :: Vo

   !  + + + ARGUMENT DEFINITIONS + + +
   !     N      - ???
   !     OFF    - ???
   !     VAL    - ???
   !     VO     - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, nvo, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL mext, omsg, omsti, wbuff

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     check buffer state

   sclu = 216
   IF (BMtflg == 1) THEN
      !       program bug
      !       invalid buffer state
      sgrp = 139
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   !     compute virtual origin for buffer operations

   nvo = Vo - VObuff
   IF (nvo < 0) THEN
      !       program bug
      !       buffer underflow
      sgrp = 140
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF
   IF (Off(1) <= 0) THEN
      IF (nvo + N > BLen) THEN
         !         program bug
         !         buffer/extension overflow
         sgrp = 141
         CALL omsti(FIle)
         CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
      END IF
   ELSE IF (nvo + Off(N) > BLen) THEN
      !         program bug
      !         buffer/extension overflow
      sgrp = 141
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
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
            sgrp = 142
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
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
            sgrp = 142
            CALL omsti(FIle)
            CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
         END IF
         VObuff = VObuff + REclt
      END IF
   END IF

END SUBROUTINE pval


!     3.5.8.2.3.2.1

SUBROUTINE rpunc(Stime, Sint, Delt)
   USE hspf_crintp_storage, ONLY: &
         bcwbti => crinv4_bcwbti, &
         deltat => crinv4_deltat, &
         ecount => crinv4_ecount, &
         file => crinv4_file, &
         frmtim => crinv4_frmtim, &
         messu => crinv4_messu, &
         msgfl => crinv4_msgfl, &
         nrem => crinv4_nrem, &
         ratio => crinv4_ratio, &
         totcom => crinv4_totcom, &
         tzero => crinv4_tzero, &
         votfrm => crinv4_votfrm, &
         votsb => crinv4_votsb
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute control words for replace access mode

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stime
   INTEGER, INTENT(IN) :: Sint
   INTEGER, INTENT(IN) :: Delt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIME  - ???
   !     SINT   - ???
   !     DELT   - simulation time interval in minutes

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- VERSION INTERP4 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: n, rem, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     check for invalid tsb
   sclu = 216
   IF (BCwbti/=1) THEN
      !       error
      !       invalid time series block encountered during setup
      !       for replace access.  block must be type uncompressed.
      sgrp = 134
      CALL omsti(FIle)
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   IF (Stime/=TZero) THEN
      n = (Stime - TZero) / DEltat
      rem = (Stime - TZero) - n * DEltat
      NRem = RAtio - rem / Delt

      IF (rem/=0) THEN
         !         starting point not at any point stored in the tsb
         VOtfrm = VOtsb + (n + 1) * TOtcom + 1
         FRmtim = Sint
      ELSE
         !         starting point at point stored in tsb but
         !         not initial point nor last point
         VOtfrm = VOtsb + TOtcom * n + 1
         FRmtim = Stime
      END IF
   ELSE
      !       starting time is at initial point of tsb
      NRem = RAtio
      VOtfrm = VOtsb + 1
      FRmtim = Stime
   END IF

END SUBROUTINE rpunc


!     3.5.2.2.1

SUBROUTINE tssds(Msgfl, Messu, Tssfl, Memn, Memsb, Amdst, Sdatim, Edatim, Volno, Trflag, Mxtstb, &
      Num, Delt, Unt, Nts, Amdcd, Frc, Tabl, Tablr)
   USE hspf_crintp_storage, ONLY: &
         baseyr => crinv3_baseyr, &
         dsdelt => crinv3_dsdelt, &
         dsfrec => crinv3_dsfrec, &
         dssec => crinv3_dssec, &
         ecount => crinv3_ecount, &
         imemnm => crinv3_imemnm, &
         keys => crinv3_keys, &
         mkind => crinv3_mkind, &
         msub => crinv3_msub, &
         nmems => crinv3_nmems, &
         outlev => crinv3_outlev, &
         svolno => crinv3_svolno, &
         units => crinv3_units
   USE hspf_run_interpreter_character_state, ONLY: memnam, &
         amdkw1, &
         memna1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check and if necessary expand a users reference to a tss
   !      dataset

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Tssfl
   CHARACTER(6), INTENT(IN) :: Memn
   INTEGER, INTENT(IN) :: Memsb
   CHARACTER(4), INTENT(IN) :: Amdst
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Volno
   INTEGER, INTENT(IN) :: Trflag
   INTEGER, INTENT(IN) :: Mxtstb
   INTEGER, INTENT(OUT) :: Num
   INTEGER, INTENT(OUT) :: Delt
   INTEGER, INTENT(OUT) :: Unt
   INTEGER, INTENT(INOUT) :: Nts
   INTEGER, INTENT(OUT) :: Amdcd
   INTEGER, INTENT(OUT) :: Frc
   INTEGER, INTENT(INOUT), DIMENSION(10, Mxtstb) :: Tabl
   REAL, INTENT(INOUT), DIMENSION(10, Mxtstb) :: Tablr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - fortran unit number of HSPF message file
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     TSSFL  - fortran unit number of time series store file
   !     MEMN   - ???
   !     MEMSB  - ???
   !     AMDST  - ???
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     VOLNO  - ???
   !     TRFLAG - ???
   !     MXTSTB - ???
   !     NUM    - ???
   !     DELT   - simulation time interval in minutes
   !     UNT    - ???
   !     NTS    - ???
   !     AMDCD  - ???
   !     FRC    - ???
   !     TABL   - ???
   !     TABLR  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP3 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(6) :: chstr
   CHARACTER(1), DIMENSION(6) :: chstr1
   INTEGER :: eyr, i, i3, i4, i6, mnum, n, nsub, ok, sclu, sgrp, syr, vomem

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr, dschk

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omsti, promem

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i3 = 3
   i4 = 4
   i6 = 6
   sclu = 216
   IF (OUtlev > 6) THEN
      WRITE(Messu, 99002)
      99002 FORMAT(" BEGIN CHECKING/EXPANDING TSS REFERENCE")
   END IF

   Nts = 0
   !     initialize unt in case dataset not found in tss
   !     subr memts needs a valid value of eunits
   Unt = 0
   IF (dschk(Messu, Msgfl, Tssfl, Volno) > 0) THEN
      !       dataset exists and label is already present in common
      !       check for data being present for all years of the run
      eyr = Edatim(1)
      syr = Sdatim(1)
      IF (Sdatim(2) == 12) THEN
         IF (Sdatim(3) == 31) THEN
            IF (Sdatim(4) == 24) THEN
               IF (Sdatim(5) == 60) syr = syr + 1
            END IF
         END IF
      END IF

      syr = syr - BAseyr
      eyr = eyr - BAseyr
      IF (syr < 1 .OR. syr > 100) THEN
         !         error-year containing initial interval of the run is
         !         outside the valid range for the dataset.
         !         valid range is from baseyr+1 through baseyr+100.
         sgrp = 80
         CALL omsti(Volno)
         CALL omsti(BAseyr)
         CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
      END IF

      IF (Trflag == 1) THEN
         IF (DSsec == 1) THEN
            !           error - dataset is write protected -
            !           unable to output data to the given
            !           external target
            sgrp = 81
            CALL omsti(Volno)
            CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
         END IF
      END IF

      IF (eyr < 1 .OR. eyr > 100) THEN
         !         error-year containing final interval of the run
         !         lies outside the valid range for the dataset.
         !         the valid range is from baseyr+1 through baseyr+100.
         sgrp = 82
         CALL omsti(Volno)
         CALL omsti(BAseyr)
         CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
      END IF

      IF (Trflag == 0) THEN
         ok = 1
         DO i = syr, eyr
            IF (KEys(i) == 0) ok = 0
         END DO
         IF (ok == 0) THEN
            !           error-one or more years of data missing in the dataset
            sgrp = 83
            CALL omsti(Volno)
            CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
         END IF
      END IF

      !       set general data
      Num = Volno
      Delt = DSdelt
      Frc = DSfrec
      Unt = UNits
      !       process access mode
      IF (Trflag == 1) THEN
         chstr(1:4) = Amdst
         Amdcd = chkstr(i4, i3, chstr1, AMdkw1)
         IF (Amdcd == 0) THEN
            !           error - unknown access mode given
            sgrp = 84
            CALL omsti(Volno)
            chstr = Amdst
            CALL omstc(i4, chstr1)
            CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
         END IF
      END IF

      !       copy member name from label to character common
      DO i = 1, NMems
         WRITE(MEmnam(i), 99001)(IMemnm(n, i), n = 1, 2)

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(a4, a2)
      END DO

      !       process member/subscript information
      IF (Memn == "      ") THEN
         !         member name is blank. all members implied
         vomem = 0
         DO i = 1, NMems
            nsub = MSub(i)
            CALL promem(Messu, Msgfl, i, vomem, Memsb, nsub, MEmnam, MKind, SVolno, OUtlev, &
                  Mxtstb, Nts, ECount, Tabl, Tablr)
            vomem = vomem + nsub
         END DO
      ELSE
         !         user has specified a single member. find it.
         chstr = Memn
         mnum = chkstr(i4, NMems, chstr1, MEmna1)

         IF (mnum > 0) THEN
            !           match found
            vomem = 0
            n = mnum - 1
            IF (n > 0) THEN
               DO i = 1, n
                  vomem = vomem + MSub(i)
               END DO
            END IF

            nsub = MSub(mnum)
            CALL promem(Messu, Msgfl, mnum, vomem, Memsb, nsub, MEmnam, MKind, SVolno, OUtlev, &
                  Mxtstb, Nts, ECount, Tabl, Tablr)

         ELSE
            !           error-given member name not found
            sgrp = 85
            CALL omsti(Volno)
            chstr = Memn
            CALL omstc(i6, chstr1)
            CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
         END IF
      END IF
   ELSE
      !       error-dataset not found in tss
      sgrp = 86
      CALL omsti(Volno)
      CALL omsg(Messu, Msgfl, sclu, sgrp, ECount)
   END IF

   IF (OUtlev > 6) THEN
      WRITE(Messu, 99003)
      99003 FORMAT(" END CHECKING/EXPANDING TSS REFERENCE")
   END IF

END SUBROUTINE tssds
