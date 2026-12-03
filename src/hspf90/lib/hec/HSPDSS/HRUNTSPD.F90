SUBROUTINE putdss(Delt, Width, Fstcal)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         deltat, &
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
         ctypi, &
         ipad, &
         pad, &
         scrsiz
   IMPLICIT NONE(TYPE, EXTERNAL)
   !*** Start of declarations
   !*** End of declarations

   !  + + + PURPOSE + + +
   !     Put values to dss file from the inpad after transforming them as
   !     necessary.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt, Width, Fstcal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - simulation time interval in minutes
   !     WIDTH  - inpad width
   !     FSTCAL - flag indicating first time span

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PUTCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sclu, dtran, retcod, sgrp, mins, juls, i, i0, ioffst, syear, smonth, nputs, npts, &
         nvals, j, place, i1, i8, i80, wid
   CHARACTER(LEN=1) :: blank
   CHARACTER(LEN=4) :: curtim
   CHARACTER(LEN=8) :: cdtype, cunits
   CHARACTER(LEN=20) :: curdat
   CHARACTER(LEN=80) :: cpath

   !  + + + FUNCTIONS + + +
   INTEGER :: ihm2m, dypmon, vydelt

   !  + + + INTRINSICS + + +
   INTRINSIC int

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i8, i80/0, 1, 8, 80/
   DATA blank/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL zipc, tim2ch, omsti, omsg, ihm2m, datjul, zofset, datymd
   EXTERNAL dypmon, vydelt, ltran, dssput, addcdt, ch2tim, omstd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 240

   IF (testfg >= 1) THEN
      WRITE(messu, 99002)
      99002 FORMAT(/, " ENTERING PUTDSS")
      WRITE(messu, 99004) Delt, deltat, Width, inpstr, inpdat
      99004 FORMAT(3X, "INPAD DELTA TIME=", i6, 3X, "DSS DELTAT TIME=", i6, 3X, "WIDTH=", i12, /, &
            3X, &
            "INPAD START TIME (MIN)=", i10, /, 3X, "INPAD START TIME (YR,MO,DY,ETC)=", 6I6)
      WRITE(messu, 99005) vopadr(1), offset(1), stkind(1), sttran(1), inmode(1), a(1), b(1)
      99005 FORMAT(3X, "VOPADR=", i6, 3X, "OFFSET=", i6, 3X, "STKIND=", i6, /, 3X, "STTRAN=", i6, &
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

   !     convert data type to character variable
   CALL zipc(i8, blank, cdtype)
   WRITE(cdtype, 99001)(ctypi(i), i = 1, 2)

   !     create dummy units string
   CALL zipc(i8, blank, cunits)

   !     initialize inpad time to start time for inpad
   CALL tim2ch(inpdat, curdat, curtim, retcod)
   IF (testfg >= 1) THEN
      WRITE(messu, 99006) inpdat, curdat, curtim, retcod
      99006 FORMAT(" INPDAT:", i4, 5I3, " CURDAT-", a20, "- CURTIM-", a8, "- RETCOD", i4)
   END IF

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
         !         compute offset of date,time from beginning of data interval

         !           target is mean - must add one deltat to starting time
         IF (stkind(1)/=1) CALL addcdt(deltat, i1, curdat, curtim)

         !         convert start time to julian
         mins = ihm2m(curtim)
         CALL datjul(curdat, juls, i)

         !         find offset in intervals, if any
         IF (Delt == deltat) THEN
            !           no agg/disagg
            nrem = 1
         ELSE IF (Delt < deltat) THEN
            !           aggregate
            CALL zofset(juls, mins, deltat, i0, ioffst)
            IF (ioffst > 0) THEN
               !             first value is not full value
               nrem = ioffst / Delt
            ELSE
               !             find number of values to aggregate

               !             get starting month and year
               CALL datymd(curdat, syear, smonth, i, i)

               !             compute initial nrem
               IF (deltat <= 11000) THEN
                  !               constant deltat
                  nrem = deltat / Delt
               ELSE IF (deltat <= 50000) THEN
                  !               monthly
                  nrem = (1440 * dypmon(syear, smonth)) / Delt
               ELSE
                  !               yearly
                  nrem = vydelt(syear) / Delt
               END IF
            END IF
            !           disaggregate
         ELSE IF (stkind(1) == 1) THEN
            !             for point, first value is not disaggregated, but is single
            nrem = 1
         ELSE
            !             first value is fully disaggregated, zero value is flag
            nrem = 0
         END IF

         !         no previous incomplete value
         aggrfg = 0

      END IF

      !       find number of values and starting offset in pad
      IF ((Fstcal == 1) .AND. (stkind(1) == 1)) THEN
         !         point target - first value is used
         npts = 0
         wid = Width
      ELSE
         !         first value not used
         npts = 1
         wid = Width - 1
      END IF

      !       calculate number of calls to dssget
      nputs = int((wid - 1) / 500) + 1

      !       call dssput - repeat nputs times
      DO i = 1, nputs

         !         number of values each call
         IF (i == nputs) THEN
            nvals = wid - (nputs - 1) * 500
         ELSE
            nvals = 500
         END IF

         IF (nvals > 0) THEN

            !           get values from inpad and transform
            DO j = 1, nvals

               !             find place in pad
               npts = npts + 1
               place = vopadr(1) + npts
               IF (place > scrsiz) THEN
                  !               error - pad overflow
                  CALL omstd(inpdat)
                  CALL omsti(vopadr(1))
                  CALL omsti(npts)
                  CALL omsti(scrsiz)
                  CALL omsti(place)
                  sgrp = 2
                  CALL omsg(messu, msgfl, sclu, sgrp, knt)
               END IF

               !             fetch value
               IF (ipad(place) == -999) THEN
                  !               value has not been defined
                  tbuff(j) = -1.0E30
               ELSE
                  !               value ok
                  tbuff(j) = pad(place)
               END IF

               !             transform if necessary
               !               a linear transformation is needed
               IF ((ltrnfg == 1) .AND. (tbuff(j) > -1.0E29)) CALL ltran(i1, a, b, tbuff(j))

            END DO

            IF (testfg >= 1) THEN
               WRITE(messu, 99007) file, cunits, cdtype, Delt, deltat, nvals, dtran, nrem, &
                     pvar(20), curdat, curtim, cpath
               99007 FORMAT(" CALLING DSSPUT", /, "FILE=", i2, " CUNITS-", a8, "- CDTYPE-", a8, &
                     "- DELT=", i5, " DELTAT=", i8, " NVALS=", i8, " DTRAN=", i2, /, "NREM=", &
                     i8, " AGGVAL=", g12.6, " CURDAT-", a20, "- CURTIM-", a4, "-", /, &
                     "CPATH-", &
                     a80, "-")
            END IF

            !           put values from dss file
            CALL dssput(file, cpath, cunits, cdtype, Delt, deltat, curdat, curtim, nvals, dtran, &
                  tbuff, nrem, pvar(20), aggrfg, retcod)

            !           increment time to start of next set of values
            IF ((Delt > deltat) .AND. (stkind(1) * i * Fstcal == 1)) THEN
               !             back up for first interval of point time series one delt,
               !             and correct starting time as already done for mean ts
               nvals = nvals - 1
               CALL addcdt(deltat, i1, curdat, curtim)
            END IF
            CALL addcdt(Delt, nvals, curdat, curtim)

         END IF

      END DO

      !       convert ending time to HSPF-style date and update instruction
      CALL ch2tim(curdat, curtim, inpdat, retcod)
   END IF

   IF (testfg >= 1) THEN
      WRITE(messu, 99003) nputs, nvals, npts
      99003 FORMAT(/, " LEAVING PUTDSS", "   NPUTS=", i6, ";  NVALS=", i6, ";  NPTS=", i6)
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(16A4)

END SUBROUTINE putdss


SUBROUTINE dssput(File, Cpath, Cunits, Cdtype, Delt, Deltat, Sdate, Stime, Nvals, Dtran, Rval, &
      Nrem, Aggval, Aggrfg, Retcod)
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
   CHARACTER(LEN=8) :: Cunits
   CHARACTER(LEN=8) :: Cdtype
   INTEGER :: Delt
   INTEGER :: Deltat
   CHARACTER(LEN=20) :: Sdate
   CHARACTER(LEN=4) :: Stime
   INTEGER :: Nvals
   INTEGER :: Dtran
   REAL :: Rval(Nvals)
   INTEGER :: Nrem
   REAL :: Aggval
   INTEGER :: Aggrfg
   INTEGER :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FILE   - DSS file index number assigned in FILES block
   !     CPATH  - pathname for data record
   !     CUNITS - unit string for data record
   !     CDTYPE - data type for data record: PER-AVER, PER-CUM, INST-VAL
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
   !     RVAL   - array to contain values
   !     NREM   - number of values remaining to aggregate, or flag to
   !            - disaggregate first value if DELT > DELTAT
   !     AGGVAL - current aggregated value
   !     AGGRFG - number of values aggregated so far
   !     RETCOD - return code

   !  + + + PARAMETERS + + +
   INTEGER :: MXARRY
   PARAMETER(MXARRY=1440)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i0, rpos, tpos, ret, iratio, syear, smonth, i, vdelt, year, month, i4, i20, n
   REAL :: tmpval(MXARRY), ratio
   CHARACTER(LEN=4) :: lctime
   CHARACTER(LEN=20) :: lcdate

   !  + + + FUNCTIONS + + +
   INTEGER :: dypmon, vydelt

   !  + + + INTRINSICS + + +
   INTRINSIC float, int, max0, max, min

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i4, i20/0, 4, 20/

   !  + + + EXTERNALS + + +
   EXTERNAL copyc, zsrts, addcdt, datymd, dypmon, vydelt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0

   !     make local copy of date and time
   CALL copyc(i20, Sdate, lcdate)
   CALL copyc(i4, Stime, lctime)

   IF (Delt == Deltat) THEN
      !       quick put
      CALL zsrts(ifltab(1, File), Cpath, lcdate, lctime, Nvals, Rval, Cunits, Cdtype, i0, Retcod)
   ELSE IF (Delt > Deltat) THEN
      !       disaggregate

      !       compute ratio in real and integer forms
      ratio = float(Delt) / float(Deltat)
      iratio = int(ratio + 0.5)

      !       begin loop to disaggregate and write
      DO rpos = 1, Nvals

         !         disaggregate single value

         IF ((rpos == 1) .AND. (Nrem == 1)) THEN
            !           first value is not disaggregated for point, reset flag
            n = 1
            Nrem = 0
         ELSE
            !           disaggregate
            n = iratio
         END IF

         DO tpos = 1, n
            IF (Dtran == 0) THEN
               !             same
               tmpval(tpos) = Rval(rpos)
            ELSE IF (Dtran == 1) THEN
               !             div
               tmpval(tpos) = Rval(rpos) / ratio
            END IF
         END DO

         !         write values
         CALL zsrts(ifltab(1, File), Cpath, lcdate, lctime, n, tmpval, Cunits, Cdtype, i0, ret)
         Retcod = max0(ret, Retcod)

         !         update for next call
         CALL addcdt(Deltat, n, lcdate, lctime)

      END DO

   ELSE
      !       aggregate

      !       back up starting date to beginning of aggregation period
      IF (Aggrfg > 0) THEN
         i = -Aggrfg
         CALL addcdt(Delt, i, lcdate, lctime)
      END IF

      !       find starting year and month
      CALL datymd(lcdate, syear, smonth, i, i)

      !       compute ratio, and integer form if constant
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

      !       aggregate values

      year = syear
      month = smonth
      tpos = 1
      rpos = 1
      tmpval(1) = Aggval
      Loop_1_1: DO

         !       begin loop on values

         !         aggregate single value
         IF (Dtran == 0) THEN
            !           aver
            tmpval(tpos) = tmpval(tpos) + Rval(rpos) / ratio
         ELSE IF (Dtran == 1) THEN
            !           sum
            tmpval(tpos) = tmpval(tpos) + Rval(rpos)
         ELSE IF (Dtran == 2) THEN
            !           max
            tmpval(tpos) = max(Rval(rpos), tmpval(tpos))
         ELSE IF (Dtran == 3) THEN
            !           min
            tmpval(tpos) = min(Rval(rpos), tmpval(tpos))
         END IF

         !         update aggregation information
         Nrem = Nrem - 1
         Aggrfg = Aggrfg + 1
         IF (Nrem <= 0) THEN
            !           done aggregating a value
            tpos = tpos + 1
            Aggrfg = 0

            !           initialize next value
            IF (Dtran == 3) THEN
               !             min
               tmpval(tpos) = 1.0E30
            ELSE IF (Dtran == 2) THEN
               !             max
               tmpval(tpos) = -1.0E30
            ELSE
               !             sum or aver
               tmpval(tpos) = 0.0
            END IF

            !           reinitialize nrem
            IF (Deltat <= 11000) THEN
               !             constant deltat
               Nrem = iratio
            ELSE IF (Deltat <= 50000) THEN
               !             monthly variable deltat
               month = month + 1
               IF (month > 12) THEN
                  !               new year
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

         !         update rpos
         rpos = rpos + 1

         !       end loop
         IF (rpos > Nvals) THEN

            !       update aggval
            Aggval = tmpval(tpos)

            !         last value is still empty, and doesn't need to be written
            IF (Aggrfg == 0) tpos = tpos - 1

            !       write values
            CALL zsrts(ifltab(1, File), Cpath, lcdate, lctime, tpos, tmpval, Cunits, Cdtype, i0, &
                  Retcod)
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1

   END IF

END SUBROUTINE dssput
