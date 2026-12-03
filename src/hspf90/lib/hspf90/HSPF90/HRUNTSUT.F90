SUBROUTINE gpdump(Ky, Gpflag, Width, Delt)
   USE hspf_tss_scratch_state, ONLY: &
         amode, &
         ncomps, &
         volcod, &
         file, &
         deltat, &
         frec, &
         lrec, &
         compr, &
         totcom, &
         fmtcls, &
         begyr, &
         tendr, &
         lgap, &
         tgap, &
         gapval, &
         ltrnfg, &
         votsb, &
         volfrm, &
         votfrm, &
         bcwbti, &
         bcwnov, &
         inpstr, &
         year, &
         mo, &
         day, &
         lpyrfg, &
         nrem, &
         tyrend, &
         frmtim, &
         tzero, &
         tlast, &
         ucnt, &
         zcnt, &
         vopadr, &
         offset, &
         stkind, &
         sttran, &
         inmode, &
         a, &
         b, &
         pvar, &
         svol, &
         snum, &
         sgrpn, &
         smemn, &
         smemsb, &
         aratio, &
         tvol, &
         tnum, &
         tgrpn, &
         tmemn, &
         tmemsb, &
         messu
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Dump instruction for debugging

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ky
   INTEGER, INTENT(IN) :: Gpflag
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Delt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KY     - ???
   !     GPFLAG - ???
   !     WIDTH  - ???
   !     DELT   - simulation time interval in minutes

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + HISTORY + + +
   !     jlk&pbd 12/7/2004 - added new info for changing an
   !                         mfact during a run

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Write headings

   IF (Gpflag/=1) THEN
      WRITE(MEssu, 99002) Ky, Width, Delt
      99002 FORMAT(1X, "TSPUT INSTRUCTION AT KEY=", 3I5)
   ELSE
      WRITE(MEssu, 99001) Ky, Width, Delt

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(1X, "TSGET INSTRUCTION AT KEY=", 3I5)
   END IF

   !     write the instruction

   WRITE(MEssu, 99003) AMode, NComps, VOlcod, FIle, DEltat, FRec, LRec, COmpr, TOtcom, FMtcls, &
         BEgyr, TEndr, LGap, TGap, GApval, LTrnfg, VOtsb, VOlfrm, VOtfrm, BCwbti, &
         BCwnov, INpstr, YEar, MO, DAy, LPyrfg, NRem, TYrend, FRmtim, TZero, TLast, &
         UCnt, ZCnt
   99003 FORMAT(1X, 10I10, /, 1X, 4I10, 1PE10.3, 5I10, /, 1X, 10I10, /1X, 3I10)

   WRITE(MEssu, 99004)(VOpadr(j), j = 1, NComps)
   99004 FORMAT(1X, "VOPADR", 20I6)
   WRITE(MEssu, 99005)(OFfset(j), j = 1, NComps)
   99005 FORMAT(1X, "OFFSET", 20I6)
   WRITE(MEssu, 99006)(STkind(j), j = 1, NComps)
   99006 FORMAT(1X, "STKIND", 20I6)
   WRITE(MEssu, 99007)(STtran(j), j = 1, NComps)
   99007 FORMAT(1X, "STTRAN", 20I6)
   WRITE(MEssu, 99008)(INmode(j), j = 1, NComps)
   99008 FORMAT(1X, "INMODE", 20I6)
   WRITE(MEssu, 99009)(A(j), j = 1, NComps)
   99009 FORMAT(1X, "A     ", 10(1PE12.5), /, 1X, 6X, 10(1PE12.5))
   WRITE(MEssu, 99010)(B(j), j = 1, NComps)
   99010 FORMAT(1X, "B     ", 10(1PE12.5), /, 1X, 6X, 10(1PE12.5))

   IF (VOlcod == 1) THEN
      !       seq
      WRITE(MEssu, 99014)(PVar(j), j = 1, 19)
      99014 FORMAT(1X, "FORMAT", 19A4)
   ELSE IF (VOlcod == 4) THEN
      !       dss
      WRITE(MEssu, 99015)(PVar(j), j = 1, 20)
      99015 FORMAT(1X, "PATH", 19A4, /, 1X, "AGGVAL", 1PE12.5)
   ELSE
      !       tss or wdm
      WRITE(MEssu, 99011)(PVar(j), j = 1, NComps)
      99011 FORMAT(1X, "PVAR  ", 10(1PE12.5), /, 1X, 6X, 10(1PE12.5))
   END IF

   WRITE(MEssu, 99012) ARatio
   99012 FORMAT(1X, "ARATIO", 1PE12.5)
   WRITE(MEssu, 99013) "SRC:", SVol, SNum, SGrpn, SMemn, SMemsb
   WRITE(MEssu, 99013) "TAR:", TVol, TNum, TGrpn, TMemn, TMemsb
   99013 FORMAT(1X, a4, 1X, a4, a2, i5, 2(1X, a4, a2), 2I5)

END SUBROUTINE gpdump


!     4.1.05

SUBROUTINE inmod(Place)
   USE hspf_tss_scratch_state, ONLY: ncomps, &
         vopadr, &
         inmode, &
         xvar, &
         testfg, &
         messu, &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Place workspace values at xvar onto pad according to the
   !     proper mode

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Place

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PLACE  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brbfg, brbpla, i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Inmode off = place new values on pad
   !     Inmode on  = add new values to current pad values

   !     Place is interval across pad row

   brbfg = 0
   IF (TEstfg >= 2) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ENTERING INMOD")
      WRITE(MEssu, 99002) Place
      99002 FORMAT(3X, "PLACE ACROSS ROW=", i12)
   END IF

   DO i = 1, NComps
      IF (INmode(i) == 1) THEN
         !         add values to current pad values
         PAd(VOpadr(i) + Place) = XVar(i) + PAd(VOpadr(i) + Place)
      ELSE
         !         put values on pad
         PAd(VOpadr(i) + Place) = XVar(i)
      END IF
      brbpla = VOpadr(i) + Place
      IF (brbfg >= 2) WRITE(MEssu, 99004) brbpla, PAd(brbpla)
      99004 FORMAT(" TSS PLACE, PAD(PLACE):  ", i10, e12.4)
   END DO

   IF (TEstfg >= 3) WRITE(MEssu, 99003)(PAd(VOpadr(i) + Place), i = 1, NComps)
   99003 FORMAT(7(3X, e16.7), /)

END SUBROUTINE inmod


!     4.1.04

SUBROUTINE ltran(N, A, B, Xvar)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Linear transformation of xvar using a and b

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: N
   REAL, INTENT(IN), DIMENSION(N) :: A
   REAL, INTENT(IN), DIMENSION(N) :: B
   REAL, INTENT(INOUT), DIMENSION(N) :: Xvar

   !  + + + ARGUMENT DEFINITIONS + + +
   !     N      - ???
   !     A      - multiplying factor for the linear transform A*X + B
   !     B      - shift value for the linear transform
   !     XVAR   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: fac
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, N
      fac = A(i)
      !       if (fac .ne. 1.0) go to 10
      IF ((abs(fac - 1.0)) > 1.0E-5) THEN
         Xvar(i) = fac * Xvar(i) + B(i)
      ELSE
         Xvar(i) = Xvar(i) + B(i)
      END IF
   END DO
END SUBROUTINE ltran


!     4.1.08

SUBROUTINE movrow(Srow, Trow, Stivl, Width)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         inpstr, &
         year, &
         tyrend, &
         stkind, &
         sttran, &
         inmode, &
         a, &
         b, &
         pvar, &
         testfg, &
         undef, &
         msgfl, &
         messu, &
         knt, &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Move a row of the pad to a target row on the pad.
   !     kind of data may be changed and the elements of the source
   !     row may be added to the elements of the target row.
   !     Note: statements with numbers from 800-999 are machine
   !     dependent and may have to be altered.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Srow
   INTEGER, INTENT(IN) :: Trow
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SROW   - ???
   !     TROW   - ???
   !     STIVL  - ???
   !     WIDTH  - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER :: endrow, i, i4, sclu, sgrp, start, strow
   REAL :: y

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL fdatim, omsg, omstd, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 237
   IF (TEstfg >= 3) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ENTERING MOVROW")
      WRITE(MEssu, 99002) Srow, Trow, STkind(1), STtran(1), A(1), B(1), INmode(1)
      99002 FORMAT(3X, "SOURCE/TARGET AND TARGET/SOURCE ADDRESSES=", 2I14, 3X, "STKIND=", i6, 3X, &
            "STTRAN=", i6, /, 3X, "A + B=", 2E16.7, 3X, "INMODE (0=OFF,1=ADD TO INPAD)=", i6)

      strow = Srow + Stivl
      endrow = Srow + Width
      WRITE(MEssu, 99003)(PAd(i), i = strow, endrow)
      99003 FORMAT(3X, "INPAD SOURCE ROW:", (/, 10(1X, 1PE11.5)))

      strow = Trow + Stivl
      endrow = Trow + Width
      WRITE(MEssu, 99004)(PAd(i), i = strow, endrow)
   END IF

   !     Case entry stkind
   i4 = STkind(1)
   SELECT CASE (i4)
   CASE (1)
   CASE (2)

      !     Case 2
      !       * mean to mean data *

      !         put undefined value on inpad
      IF (Stivl == 1) PAd(Trow + 1) = UNdef

      DO i = Stivl + 1, Stivl + Width - 1
         y = PAd(Srow + i)

         !         perform linear transformation
         !         if (a(1) .eq. 1.0) go to 150
         IF ((abs(A(1) - 1.0)) >= 1.0E-5) y = A(1) * y
         y = y + B(1)

         IF (INmode(1)/=1) THEN
            PAd(Trow + i) = y
         ELSE
            PAd(Trow + i) = y + PAd(Trow + i)
         END IF
      END DO

      !     Endcase stkind

      IF (TEstfg >= 3) WRITE(MEssu, 99004)(PAd(i), i = strow, endrow)
      RETURN
   CASE (3)

      !     Case 3
      !       * point to mean data *

      !       srow and trow may be identical

      IF (Stivl == 1) THEN
         !         get first point
         PVar(1) = PAd(Srow + Stivl)
         !         put undefined value on inpad
         PAd(Trow + 1) = UNdef
      END IF

      DO i = Stivl + 1, Stivl + Width - 1

         !         calculate average
         y = (PVar(1) + PAd(Srow + i)) / 2.0
         PVar(1) = PAd(Srow + i)

         !         perform linear transformation
         !         if (a(1) .eq. 1.0) go to 355
         IF ((abs(A(1) - 1.0)) >= 1.0E-5) y = A(1) * y
         y = y + B(1)

         IF (INmode(1)/=1) THEN
            PAd(Trow + i) = y
         ELSE
            PAd(Trow + i) = y + PAd(Trow + i)
         END IF

      END DO
      IF (TEstfg >= 3) WRITE(MEssu, 99004)(PAd(i), i = strow, endrow)
      RETURN
   CASE (4)

      !     * error case *
      CALL fdatim(INpstr, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(STkind(1))
      CALL omsti(i)
      CALL omsti(FIle)
      sgrp = 1
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      IF (TEstfg >= 3) WRITE(MEssu, 99004)(PAd(i), i = strow, endrow)
      RETURN
   END SELECT

   !     Case 1
   !       * point to point data *

   IF (Stivl == 1) THEN
      !         need to move initial value
      start = Stivl
   ELSE
      !         no initial value
      start = Stivl + 1
   END IF

   DO i = start, Stivl + Width - 1
      y = PAd(Srow + i)

      !         perform linear transformation
      !         if (a(1) .eq. 1.0) go to 70
      IF ((abs(A(1) - 1.0)) >= 1.0E-5) y = A(1) * y
      y = y + B(1)

      IF (INmode(1)/=1) THEN
         PAd(Trow + i) = y
      ELSE
         PAd(Trow + i) = y + PAd(Trow + i)
      END IF
   END DO
   IF (TEstfg >= 3) WRITE(MEssu, 99004)(PAd(i), i = strow, endrow)
   99004 FORMAT(3X, "INPAD TARGET ROW:", (/, 10(1X, 1PE11.5)))

END SUBROUTINE movrow


FUNCTION vydelt(Year)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate number of minutes in a year, accounting for leap year

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Year

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YEAR   - year

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: min365, minday

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: lpyrfg, mins

   !  + + + FUNCTIONS + + +
   INTEGER :: vydelt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA minday, min365/1440, 525600/

   !  + + + EXTERNALS + + +
   EXTERNAL lpyear

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL lpyear(Year, lpyrfg)

   mins = min365
   !       add leap day
   IF (lpyrfg == 1) mins = mins + minday

   vydelt = mins

END FUNCTION vydelt
