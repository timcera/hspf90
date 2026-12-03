SUBROUTINE getdss(Delt, Width, Fstcal)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         deltat, &
         gapval, &
         ltrnfg, &
         inpstr, &
         mo, &
         nrem, &
         vopadr, &
         offset, &
         stkind, &
         sttran, &
         inmode, &
         a, &
         b, &
         pvar, &
         inpdat, &
         testfg, &
         msgfl, &
         messu, &
         knt, &
         tbuff, &
         aggrfg, &
         pad, &
         scrsiz
   IMPLICIT NONE(TYPE, EXTERNAL)
   !*** Start of declarations
   !*** End of declarations

   !  + + + PURPOSE + + +
   !     get values from dss file, transform them and fill a row on
   !     the inpad

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt, Width, Fstcal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - simulation time interval in minutes
   !     WIDTH  - inpad width

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sclu, dtran, i80, retcod, sgrp, ngets, npts, i, nvals, i4, i20, i64, j, i1, place, &
         fstfg, wid, mins, juls, i0, ioffst, syear, smonth, lnrem, laggfg
   REAL :: curval(1)
   CHARACTER(LEN=1) :: blank
   CHARACTER(LEN=4) :: curtim
   CHARACTER(LEN=8) :: cunits, cdtype
   CHARACTER(LEN=20) :: curdat
   CHARACTER(LEN=80) :: cpath

   !  + + + FUNCTIONS + + +
   INTEGER :: dypmon, vydelt, ihm2m

   !  + + + INTRINSICS + + +
   INTRINSIC int

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i4, i20, i64, i80/0, 1, 4, 20, 64, 80/
   DATA blank/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL zipc, tim2ch, omsti, omstc, omsg, dssget, ltran, addcdt
   EXTERNAL ch2tim, ihm2m, zofset, datjul, datymd, dypmon, vydelt
   EXTERNAL omstd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 239

   IF (testfg >= 1) THEN
      WRITE(messu, 99003)
      99003 FORMAT(/, " ENTERING GETDSS")
      WRITE(messu, 99005) Delt, deltat, Width, inpstr, inpdat
      99005 FORMAT(3X, "INPAD DELTA TIME=", i6, 3X, "DSS DELTAT TIME=", i6, 3X, "WIDTH=", i12, /, &
            3X, &
            "INPAD START TIME (MIN)=", i10, /, 3X, "INPAD START TIME (YR,MO,DY,ETC)=", 6I6)
      WRITE(messu, 99006) vopadr(1), offset(1), stkind(1), sttran(1), inmode(1), a(1), b(1)
      99006 FORMAT(3X, "VOPADR=", i6, 3X, "OFFSET=", i6, 3X, "STKIND=", i6, /, 3X, "STTRAN=", i6, &
            3X, &
            "INMODE=", i6, /, 3X, "A=", e18.6, 6X, "B=", e18.6)
   END IF

   !     find transformation code
   IF ((sttran(1) == 1) .OR. (sttran(1) == 3)) THEN
      !       same/aver
      dtran = 0
   ELSE IF ((sttran(1) == 2) .OR. (sttran(1) == 4)) THEN
      !       sum/div
      dtran = 1
   ELSE IF (sttran(1) == 5) THEN
      !       max
      dtran = 3
   ELSE IF (sttran(1) == 6) THEN
      !       min
      dtran = 2
   ELSE
      !       convert intp/last to same/aver
      dtran = 0
   END IF

   !     convert pathname to character variable
   CALL zipc(i80, blank, cpath)
   WRITE(cpath, 99001)(pvar(i), i = 1, 16)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(16A4)

   !     initialize inpad time to start time for inpad
   CALL tim2ch(inpdat, curdat, curtim, retcod)

   IF (retcod/=0) THEN
      !       error - converting time
      CALL omsti(inpdat(1))
      CALL omsti(inpdat(2))
      CALL omsti(inpdat(3))
      CALL omsti(inpdat(4))
      CALL omsti(inpdat(5))
      CALL omsti(inpdat(6))
      CALL omsti(retcod)
      sgrp = 1
      CALL omsg(messu, msgfl, sclu, sgrp, knt)
   ELSE
      !       process
      IF (Fstcal == 1) THEN
         !         adjust starting date, and number of values

         IF (stkind(1)/=1) THEN
            !           first value not used
            j = min0(Delt, deltat)
            CALL addcdt(j, i1, curdat, curtim)
         END IF

         !         find offset in intervals, if any
         IF (Delt == deltat) THEN
            !           no agg/disagg
            nrem = 0
         ELSE IF (Delt < deltat) THEN
            !           disaggregate

            !           convert start time to julian
            mins = ihm2m(curtim)
            CALL datjul(curdat, juls, i)
            CALL zofset(juls, mins, deltat, i0, ioffst)
            aggrfg = ioffst / Delt - 1
            !           find number of values to disaggregate

            !           get starting month and year
            CALL datymd(curdat, syear, smonth, i, i)

            !           compute  initial nrem
            IF (deltat <= 11000) THEN
               !             constant deltat
               nrem = deltat / Delt
            ELSE IF (deltat <= 50000) THEN
               !             monthly
               nrem = (1440 * dypmon(syear, smonth)) / Delt
            ELSE
               !             yearly
               nrem = vydelt(syear) / Delt
            END IF
            !           account for offset
            IF (aggrfg >= 0) THEN
               !             offset was nonzero
               nrem = nrem - aggrfg
            ELSE
               !             offset was zero
               aggrfg = nrem - 1
               nrem = 1
            END IF

            !           aggregate
         ELSE IF (stkind(1) == 1) THEN
            !             point target, first value is single
            aggrfg = 1
            nrem = 1
         ELSE
            !             mean target, first value is aggregated normally
            aggrfg = 0
            nrem = 0
         END IF
      END IF

      !       find number of values and starting offset in pad
      IF ((Fstcal == 1) .AND. (stkind(1) == 1)) THEN
         npts = 0
         wid = Width
      ELSE
         npts = 1
         wid = Width - 1
      END IF

      !       calculate number of calls to dssget
      ngets = int((wid - 1) / 500) + 1

      !       call dssget and place data on pad - repeat ngets times
      DO i = 1, ngets

         !         number of values each call
         IF (i == ngets) THEN
            nvals = wid - (ngets - 1) * 500
         ELSE
            nvals = 500
         END IF

         IF (nvals > 0) THEN
            !           get values from dss file
            lnrem = nrem
            laggfg = aggrfg
            CALL dssget(file, cpath, Delt, deltat, curdat, curtim, gapval, nvals, dtran, lnrem, &
                  laggfg, tbuff, cunits, cdtype, retcod)

            fstfg = 1
            IF (retcod > 10) THEN
               !             error - program bug
               CALL omsti(nvals)
               CALL omsti(file)
               CALL omstc(i4, curtim)
               CALL omstc(i20, curdat)
               CALL omstc(i64, cpath)
               CALL omsti(retcod)
               sgrp = 2
               CALL omsg(messu, msgfl, sclu, sgrp, knt)
            ELSE IF (retcod/=0) THEN
               !             warn user about missing values
               CALL omsti(nvals)
               CALL omsti(file)
               CALL omstc(i4, curtim)
               CALL omstc(i20, curdat)
               CALL omstc(i64, cpath)
               CALL omsti(retcod)
               sgrp = 3
               CALL omsg(messu, msgfl, sclu, sgrp, knt)
            END IF
            nrem = lnrem
            aggrfg = laggfg

            !           transform and place data values on inpad
            DO j = 1, nvals

               IF (fstfg/=0) THEN
                  !               first data pt was available
                  curval(1) = tbuff(j)
                  !               first data pt not available
               ELSE IF (j/=1) THEN
                  !                 all other data pts
                  curval(1) = tbuff(j - 1)
                  !                 this is the first data pt
               ELSE IF ((stkind(1) == 1) .OR. (stkind(1) == 3)) THEN
                  !                   point time series, use second pt
                  curval(1) = tbuff(1)
               ELSE
                  !                   mean time series, use undefined value
                  curval(1) = -1.0E+30
               END IF

               !               a linear transformation is needed
               IF ((ltrnfg == 1) .AND. (curval(1) > -1.0E29)) CALL ltran(i1, a, b, curval)
               npts = npts + 1
               place = vopadr(1) + npts
               IF (place > scrsiz) THEN
                  !               error - pad overflow
                  CALL omstd(inpdat)
                  CALL omsti(vopadr(1))
                  CALL omsti(npts)
                  CALL omsti(scrsiz)
                  CALL omsti(place)
                  sgrp = 4
                  CALL omsg(messu, msgfl, sclu, sgrp, knt)
               END IF
               IF (inmode(1) == 1) THEN
                  !               add values to current contents of row
                  pad(place) = pad(place) + curval(1)
                  IF (testfg >= 2) WRITE(messu, 99002) place, pad(place)
               ELSE
                  !               replace current contents of row with values
                  pad(place) = curval(1)
                  IF (testfg >= 2) WRITE(messu, 99002) place, pad(place)
               END IF
            END DO

            !           increment time to start of next set of values
            IF ((stkind(1) == 1) .AND. (Fstcal == 1) .AND. (i == 1) .AND. (Delt > deltat)) THEN
               !             correct start date for point time series
               CALL addcdt(deltat, i1, curdat, curtim)
               nvals = nvals - 1
            ELSE IF (fstfg == 0) THEN
               !             start date already moved up by one delt
               nvals = nvals - 1
            END IF
            CALL addcdt(Delt, nvals, curdat, curtim)

         END IF

      END DO

      !       convert ending time to HSPF-style date and update instruction
      CALL ch2tim(curdat, curtim, inpdat, retcod)
   END IF

   IF (testfg >= 1) THEN
      WRITE(messu, 99004) ngets, nvals, npts
      99004 FORMAT(/, " LEAVING GETDSS", "   NGETS=", i6, ";  NVALS=", i6, ";  NPTS=", i6)
   END IF
   99002 FORMAT(" DSS PLACE, PAD(PLACE):  ", i10, e12.4)

END SUBROUTINE getdss


SUBROUTINE dssget(File, Cpath, Delt, Deltat, Sdate, Stime, Gapval, Nvals, Dtran, Nrem, Aggrfg, &
      Rval, Cunits, Cdtype, Retcod)
   USE hspf_dss_file_state, ONLY: &
         ifltab
   IMPLICIT NONE(TYPE, EXTERNAL)
   !*** Start of declarations
   !*** End of declarations

   !  + + + PURPOSE + + +
   !     get timeseries data from a DSS data record

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: File
   CHARACTER(LEN=80) :: Cpath
   INTEGER :: Delt
   INTEGER :: Deltat
   CHARACTER(LEN=20) :: Sdate
   CHARACTER(LEN=4) :: Stime
   REAL :: Gapval
   INTEGER :: Nvals
   INTEGER :: Dtran
   INTEGER :: Nrem
   INTEGER :: Aggrfg
   REAL :: Rval(Nvals)
   CHARACTER(LEN=8) :: Cunits
   CHARACTER(LEN=8) :: Cdtype
   INTEGER :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FILE   - DSS file index number assigned in FILES block
   !     CPATH  - pathname for data record
   !     DELT   - time step in minutes
   !     DELTAT - time interval of data
   !     SDATE  - starting date in DSS character format
   !     STIME  - starting time in minutes
   !     GAPVAL - value to fill missing data
   !     NVALS  - number of values to retrieve
   !     DTRAN  - transformation code
   !              0 - ave (aggregate) or same (disaggregate)
   !              1 - sum (aggregate) or div (disaggregate)
   !              2 - min
   !              3 - max
   !     NREM   - number of values remaining to disaggregate, (or -1 for first
   !              value single); or aggregate flag: 0 - first value normal,
   !              1 - first value single
   !     AGGRFG - on disaggregate, number of values disaggregated so far
   !     RVAL   - array to contain values
   !     CUNITS - unit attribute of data
   !     CDTYPE - data type
   !     RETCOD - return code

   !  + + + PARAMETERS + + +
   INTEGER :: MXARRY
   PARAMETER(MXARRY=1440)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i4, i20, i, rpos, iratio, ret, tpos, missfg, span, nget, syear, smonth, year, month, &
         n, vdelt
   REAL :: tmpval(MXARRY), ratio
   CHARACTER(LEN=4) :: lctime
   CHARACTER(LEN=20) :: lcdate

   !  + + + FUNCTIONS + + +
   INTEGER :: dypmon, vydelt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i4, i20/4, 20/

   !  + + + EXTERNALS + + +
   EXTERNAL copyc, zrrts, addcdt, datymd, dypmon, vydelt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0

   !     make local copy of date and time
   CALL copyc(i20, Sdate, lcdate)
   CALL copyc(i4, Stime, lctime)

   IF (Delt == Deltat) THEN
      !       no transformation needed
      n = Nvals
      CALL zrrts(ifltab(1, File), Cpath, lcdate, lctime, n, Rval, Cunits, Cdtype, i, Retcod)
      IF (Retcod/=0) THEN
         !         fill in missing values
         DO i = 1, Nvals
            !             fill missing value
            IF ((Rval(i) == -901.0) .OR. (Rval(i) == -902.0)) Rval(i) = Gapval
         END DO
      END IF
   ELSE IF (Delt > Deltat) THEN
      !       aggregate

      !       compute ratio in real and integer forms
      ratio = float(Delt) / float(Deltat)
      iratio = int(ratio + 0.5)

      !       begin loop to read and aggregate
      rpos = 1
      Loop_1_1: DO

         IF (Nrem == 1) THEN
            !           read first value of point series not aggregated
            n = 1
         ELSE
            !           read enough data to make one delt
            n = iratio
         END IF
         CALL zrrts(ifltab(1, File), Cpath, lcdate, lctime, n, tmpval, Cunits, Cdtype, i, ret)
         Retcod = max0(Retcod, ret)

         IF (Nrem == 1) THEN
            !           first value of point time series is not aggregated
            Rval(rpos) = tmpval(1)
         ELSE
            !           aggregate values

            !           set initial value
            IF (Dtran == 2) THEN
               !             min
               Rval(rpos) = 1.0E30
            ELSE IF (Dtran == 3) THEN
               !             max
               Rval(rpos) = -1.0E30
            ELSE
               !             aver or sum
               Rval(rpos) = 0.0
            END IF
            missfg = 0

            !           loop on values read
            DO tpos = 1, iratio

               IF ((Gapval < 0.0) .AND. (ret/=0)) THEN
                  !               check for missing values
                  !                 missing value found
                  IF ((tmpval(tpos) == -901.0) .OR. (tmpval(tpos) == -902.0)) missfg = 1
               END IF
               !             aggregate single value
               IF (Dtran == 0) THEN
                  !               aver
                  Rval(rpos) = Rval(rpos) + tmpval(tpos) / ratio
               ELSE IF (Dtran == 1) THEN
                  !               sum
                  Rval(rpos) = Rval(rpos) + tmpval(tpos)
               ELSE IF (Dtran == 2) THEN
                  !               min
                  Rval(rpos) = min(Rval(rpos), tmpval(tpos))
               ELSE IF (Dtran == 2) THEN
                  !               max
                  Rval(rpos) = max(Rval(rpos), tmpval(tpos))
               END IF
            END DO
            !             aggregated value is missing
            IF (missfg == 1) Rval(rpos) = Gapval
         END IF

         !         update for next call
         rpos = rpos + 1
         IF (Nrem == 1) THEN
            !           read first value of point series not aggregated
            n = 1
            Nrem = 0
         ELSE
            !           read enough data to make one delt
            n = iratio
         END IF
         CALL addcdt(Deltat, n, lcdate, lctime)

         !         end of do-until loop
         IF (rpos > Nvals) EXIT Loop_1_1
      END DO Loop_1_1

   ELSE
      !       disaggregate

      !       compute offset of date,time from beginning of data interval

      !       find starting year and month
      CALL datymd(lcdate, syear, smonth, i, i)

      !       compute ratio if constant (weekly or shorter interval)
      IF (Deltat <= 11000) THEN
         !         compute ratio in real and integer forms
         ratio = float(Deltat) / float(Delt)
         iratio = int(ratio + 0.5)
      ELSE IF (Deltat <= 50000) THEN
         !         monthly initial ratio
         vdelt = 1440 * dypmon(syear, smonth)
         ratio = float(vdelt) / float(Delt)
      ELSE
         !         yearly initial ratio
         vdelt = vydelt(syear)
         ratio = float(vdelt) / float(Delt)
      END IF

      !       compute number of values to cover or exceed span including
      !       offset
      span = Delt * (Nvals + Aggrfg)
      IF (Deltat <= 11000) THEN
         !         compute from constant data interval
         nget = (span - 1) / Deltat + 1
      ELSE
         !         count off enough monthly or yearly values
         nget = 0
         year = syear
         month = smonth
         Loop_1_2: DO
            nget = nget + 1
            IF (Deltat <= 50000) THEN
               !             count off one month
               span = span - (1440 * dypmon(year, month))
               month = month + 1
               IF (month > 12) THEN
                  month = 1
                  year = year + 1
               END IF
            ELSE
               !             yearly - deltat is 365 days worth of minutes
               span = span - vydelt(year)
               year = year + 1
            END IF

            !         done when span is zero or negative
            IF (span <= 0) EXIT Loop_1_2
         END DO Loop_1_2

      END IF

      !       get data
      n = nget
      CALL zrrts(ifltab(1, File), Cpath, lcdate, lctime, n, tmpval, Cunits, Cdtype, i, Retcod)

      !       disaggregate values

      year = syear
      month = smonth
      rpos = 1
      tpos = 1
      Loop_1_3: DO

         !       loop on values read

         missfg = 0
         IF (Retcod/=0) THEN
            !           check current value for missing
            !             set missing flag
            IF ((tmpval(tpos) == -901.0) .OR. (tmpval(tpos) == -902.0)) missfg = 1
         END IF

         !         disaggregate a single value
         IF (missfg == 1) THEN
            !           missing value, so fill with gapval regardless of
            !           transform functional
            Rval(rpos) = Gapval
         ELSE IF (Dtran == 1) THEN
            !           div
            Rval(rpos) = tmpval(tpos) / ratio
         ELSE
            !           same
            Rval(rpos) = tmpval(tpos)
         END IF

         !         update disaggregation information
         Nrem = Nrem - 1
         Aggrfg = Aggrfg + 1
         IF (Nrem <= 0) THEN
            !           done disaggregating a value
            tpos = tpos + 1
            Aggrfg = 0

            !           reinitialize nrem
            IF (Deltat <= 11000) THEN
               !             use constant ratio
               Nrem = iratio
            ELSE IF (Deltat <= 50000) THEN
               !             monthly variable deltat
               month = month + 1
               IF (month > 12) THEN
                  month = 1
                  year = year + 1
               END IF
               vdelt = 1440 * dypmon(year, month)
               Nrem = vdelt / Delt
               ratio = float(vdelt) / float(Delt)
            ELSE
               !             yearly variable deltat
               year = year + 1
               vdelt = vydelt(year)
               Nrem = vdelt / Delt
               ratio = float(vdelt) / float(Delt)
            END IF
         END IF

         !         update tpos
         rpos = rpos + 1

         IF (rpos > Nvals) EXIT Loop_1_3
      END DO Loop_1_3

   END IF

END SUBROUTINE dssget
