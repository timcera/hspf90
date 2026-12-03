FUNCTION bcwcal(Bcwbti, Bcwnov)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate a bcw from BCWBTI, BCWNOV

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Bcwbti
   INTEGER, INTENT(IN) :: Bcwnov

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BCWBTI - block control word type indicator
   !     BCWNOV - number of time frames represented by the tsb

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   INTEGER :: bcwcal

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   bcwcal = Bcwbti * 65536 + Bcwnov

END FUNCTION bcwcal


!     1.2.24

SUBROUTINE bcwspl(Bcw, Bcwbti, Bcwnov)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Split up a bcw into BCWBTI, BCWNOV

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Bcw
   INTEGER, INTENT(OUT) :: Bcwbti
   INTEGER, INTENT(OUT) :: Bcwnov

   !  + + + ARGUMENT DEFINITIONS + + +
   !     BCW    - ???
   !     BCWBTI - block control word type indicator
   !     BCWNOV - number of time frames represented by the tsb

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Bcwnov = 0
   Bcwbti = Bcw
   IF (Bcw > 0) THEN
      Bcwbti = Bcw / 65536
      Bcwnov = Bcw - (Bcwbti * 65536)
   END IF

END SUBROUTINE bcwspl


!     1.2.20

SUBROUTINE mext(Reclt, Blen, Badr, Tbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Move extension into buffer area as needed

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Reclt
   INTEGER, INTENT(IN) :: Blen
   INTEGER, INTENT(INOUT) :: Badr
   REAL, INTENT(INOUT), DIMENSION(Blen) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RECLT  - length of buffer portion of tbuff
   !     BLEN   - length of tbuff in real words
   !     BADR   - largest address filled in vector tbuff
   !     TBUFF  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: next

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   next = Badr - Reclt
   Badr = next
   IF (Badr < 0) Badr = 0
   DO WHILE ((next > 0))
      Tbuff(next) = Tbuff(Reclt + next)
      next = next - 1
   END DO

END SUBROUTINE mext


!     1.2.16

SUBROUTINE rbuff(Rec, Recl, Tssfl, Buff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read rec-th record into buff from file tssfl

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rec
   INTEGER, INTENT(IN) :: Recl
   INTEGER, INTENT(IN) :: Tssfl
   REAL, INTENT(OUT), DIMENSION(Recl) :: Buff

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

   READ(Tssfl, REC=Rec) Buff

END SUBROUTINE rbuff


!     4.1.01

SUBROUTINE tfune
   USE hspf_tss_scratch_state, ONLY: ncomps, &
         stkind, &
         xold, &
         xnew, &
         xvar, &
         testfg, &
         uflag, &
         zflag, &
         messu
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform functional operations for the tss when the source
   !     time interval = target time interval.  fills workspace with
   !     values.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (TEstfg >= 2) WRITE(MEssu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING TFUNE")

   !     Set flags to on here.  they are set off in the loop if a
   !     Nonzero or undefined value is found.
   ZFlag = 1
   UFlag = 1

   DO i = 1, NComps
      IF (STkind(i) >= 3) THEN

         !         point to mean data

         !         use average
         XVar(i) = (XOld(i) + XNew(i)) / 2
      ELSE
         !         stkind is 1 or 2
         !         point to point or mean to mean data

         !         use same value
         XVar(i) = XNew(i)
      END IF

      !       set flag off if value is nonzero or undefined
      !       if (xvar(i) .ne. 0.0) zflag= 0
      IF ((abs(XVar(i))) > 0.0) ZFlag = 0
      IF (XVar(i) > -1.0E15) UFlag = 0

      !     Enddo
   END DO

   IF (TEstfg >= 2) WRITE(MEssu, 99002) ZFlag, UFlag, (XVar(i), i = 1, NComps)
   99002 FORMAT(3X, "ZERO FLAG=", i6, 3X, "UNDEFINED FLAG=", i6, 3X, 4(e16.7, 2X), &
         (/, 3X, 7(e16.7, 2X)))

END SUBROUTINE tfune


!     4.1.02

SUBROUTINE tfung(Ttime, Sdt)
   USE hspf_tss_scratch_state, ONLY: ncomps, &
         stkind, &
         sttran, &
         xold, &
         xnew, &
         xvar, &
         txold, &
         rratio, &
         uflag, &
         zflag
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Functional operations for the tss when the source time
   !     interval > target time interval

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ttime
   INTEGER, INTENT(IN) :: Sdt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TTIME - target time in minutes
   !     SDT   - source time interval

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i4
   REAL :: p

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     rratio = sdt/target time interval

   !     set flags to on here-then they are set to off in the
   !     loop if non-zero/defined values are found
   ZFlag = 1
   UFlag = 1
   p = float(Ttime - TXold) / float(Sdt)

   DO i = 1, NComps
      i4 = STkind(i)
      SELECT CASE (i4)
      CASE (1)
      CASE (2)

         !           mean to mean- two cases-same=1,divide=2
         IF (STtran(i)/=1) THEN
            XVar(i) = XNew(i) / RRatio
         ELSE
            XVar(i) = XNew(i)
         END IF
         GOTO 50
      CASE (3)

         !           point to mean - interpolate to the average value
         p = p - 0.5 / RRatio
         IF (p < 0.0) p = 0.0
         XVar(i) = XOld(i) + p * (XNew(i) - XOld(i))
         GOTO 50
      END SELECT

      !           point to point - interpolate
      XVar(i) = XOld(i) + p * (XNew(i) - XOld(i))

      !       if (xvar(i) .ne. 0) zflag= 0
      50 IF ((abs(XVar(i))) > 0.0) ZFlag = 0
      IF (XVar(i) > -1.0E15) UFlag = 0
   END DO
END SUBROUTINE tfung


!     4.1.03

SUBROUTINE tfunl(Ttime)
   USE hspf_tss_scratch_state, ONLY: ncomps, &
         stkind, &
         sttran, &
         xold, &
         xnew, &
         xvar, &
         txnew, &
         rratio
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Functional operations for the tss when source time
   !     interval < target time interval

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ttime

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TTIME - target time in minutes from start of run

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- GETCOM  + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i4
   REAL :: xn, xv

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, NComps
      xn = XNew(i)
      xv = XVar(i)

      i4 = STkind(i)
      SELECT CASE (i4)
      CASE (1)
      CASE (2)

         !           mean to mean data

         i4 = STtran(i) - 2
         SELECT CASE (i4)
         CASE (1)
         CASE (2)

            !               sum - 4
            xv = xv + xn
            GOTO 50
         CASE (3)

            !               max - 5
            xv = max(xv, xn)
            GOTO 50
         CASE (4)

            !               min - 6
            xv = min(xv, xn)

            GOTO 50
         END SELECT
         !               average - 3
         xv = xv + xn
         IF (TXnew == Ttime) xv = xv / RRatio
         GOTO 50
      CASE (3)

         !           point to mean

         i4 = STtran(i) - 2
         SELECT CASE (i4)
         CASE (1)
         CASE (2)

            !               sum - 4
            xv = xv + xn + XOld(i)
            IF (TXnew == Ttime) xv = xv / 2
            GOTO 50
         CASE (3)

            !               mx - 5
            xv = max(xv, xn)
            GOTO 50
         CASE (4)

            !               min - 6
            xv = min(xv, xn)
            GOTO 50
         END SELECT

         !               average - 3
         xv = xv + xn + XOld(i)
         IF (TXnew == Ttime) xv = xv / (2 * RRatio)
         GOTO 50
      END SELECT
      !           point to point data-get last value
      xv = xn
      50 XVar(i) = xv
   END DO

END SUBROUTINE tfunl


!     4.1.09

SUBROUTINE xvinit(Ncomps, File, Frmtim, Messu, Sttran, Tyrend, Year, Msgfl, Testfg, Knt, Xvar)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Initialize the xvar values when source < target time interval

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ncomps
   INTEGER, INTENT(IN) :: File
   INTEGER, INTENT(IN) :: Frmtim
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN), DIMENSION(20) :: Sttran
   INTEGER, INTENT(IN) :: Tyrend
   INTEGER, INTENT(IN) :: Year
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Testfg
   INTEGER, INTENT(INOUT) :: Knt
   REAL, INTENT(OUT), DIMENSION(20) :: Xvar

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NCOMPS - ???
   !     FILE   - ???
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     FRMTIM - ???
   !     STTRAN - ???
   !     TYREND - ???
   !     YEAR   - ???
   !     MSGFL  - fortran unit number of HSPF message file
   !     TESTFG - ???
   !     KNT    - ???
   !     XVAR   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER :: i, i4, sclu, sgrp
   REAL :: max, min

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, omsg, omstd, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 208
   IF (Testfg >= 2) WRITE(Messu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING XVINIT")

   max = 1.0E30
   min = -1.0E30

   DO i = 1, Ncomps

      !       case entry sttran
      i4 = Sttran(i)
      SELECT CASE (i4)
      CASE (1)
         GOTO 50
      CASE (2)
         GOTO 50
      CASE (3)
      CASE (4)
      CASE (5)

         !       case max   sttran=5
         Xvar(i) = min
         CYCLE
      CASE (6)

         !       case min   sttran=6
         Xvar(i) = max
         CYCLE
      CASE (7)
         GOTO 50
      CASE (8)

         !       case last  sttran=8
         Xvar(i) = 0.0
         CYCLE
      END SELECT

      !       case average,sum     sttran= 3,4
      Xvar(i) = 0.0
      CYCLE

      !       case error
      50 CALL fdatim(Frmtim, Year, Tyrend, datim)
      CALL omstd(datim)
      CALL omsti(File)
      sgrp = 1
      CALL omsti(Sttran(i))
      CALL omsti(i)
      CALL omsti(File)
      CALL omsg(Messu, Msgfl, sclu, sgrp, Knt)

      !       endcase

   END DO

END SUBROUTINE xvinit
