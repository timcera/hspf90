SUBROUTINE copy(Stivl, Width)
   USE hspf_scratch_ccopy, ONLY: copyno, &
         datim, &
         delt, &
         imnfp, &
         iptfp, &
         messu, &
         mnval, &
         nday, &
         ndays, &
         nmn, &
         npt, &
         omnfp, &
         optfp, &
         ptval, &
         spafp, &
         spaknd, &
         spivl, &
         spnund, &
         spopno, &
         spout
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Copy a set of point- and/or mean-valued time series

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - in inpad row
   !     WIDTH  - of inpad row

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION COPY2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dum1, dum2, dum3, dum4, dum5, dum6, i1, i12, idelt, ivl, ivl1, msgfl, n, pivlno

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA optyp/"COPY  "/

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, specl, upquan

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ivl = Stivl - 1
   ivl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))
   pivlno = 0
   i1 = 1
   i12 = 12

   IF ((Stivl == 1) .AND. (NPt > 0)) THEN
      !       put initial values of point-valued time series into inpad
      !       transfer from input row to temporary array
      DO n = 1, NPt
         IF (IPtfp(n) > 0) THEN
            IF (OPtfp(n)/=IPtfp(n)) PTval(n) = PAd(IPtfp(n) + ivl1)
         END IF
      END DO
      !       transfer from temporary array to output row
      DO n = 1, NPt
         IF ((OPtfp(n) > 0) .AND. (IPtfp(n) > 0)) THEN
            IF (OPtfp(n)/=IPtfp(n)) PAd(OPtfp(n) + ivl1) = PTval(n)
         END IF
      END DO
   END IF

   !     time loop
   DO ivl = Stivl, Width + Stivl - 1
      ivl1 = ivl1 + 1
      SPivl = SPivl + 1

      !       increment date/time
      CALL addtim(idelt, NDay, i1, i12, DAtim, pivlno, NDays, dum1, dum2, dum3, dum4, dum5, dum6)

      !         special actions are being taken and there is at least one left
      IF (SPafp > 0 .AND. SPafp <= SPaknd) CALL specl(optyp, COpyno, SPaknd, SPopno, DAtim, MEssu, &
            & msgfl, SPivl, SPout, SPnund, SPafp)

      IF (NPt > 0) THEN
         !         copy point-valued time series to osv
         DO n = 1, NPt
            IF (IPtfp(n) > 0) PTval(n) = PAd(IPtfp(n) + ivl1)
         END DO
      END IF

      IF (NMn > 0) THEN
         !         copy mean-valued time series to osv
         DO n = 1, NMn
            IF (IMnfp(n) > 0) MNval(n) = PAd(IMnfp(n) + ivl1)
         END DO
      END IF

      IF (NPt > 0) THEN
         !         copy point-valued time series from osv to output
         DO n = 1, NPt
            IF ((OPtfp(n) > 0) .AND. (IPtfp(n) > 0)) THEN
               IF (OPtfp(n)/=IPtfp(n)) PAd(OPtfp(n) + ivl1) = PTval(n)
            END IF
         END DO
      END IF

      IF (NMn > 0) THEN
         !         copy mean-valued time series from osv to output
         DO n = 1, NMn
            IF ((OMnfp(n) > 0) .AND. (IMnfp(n) > 0)) THEN
               IF (OMnfp(n)/=IMnfp(n)) PAd(OMnfp(n) + ivl1) = MNval(n)
            END IF
         END DO
      END IF

      !       update pipes for user-defined variable quantities
      CALL upquan(SPivl, SPopno)

   END DO

END SUBROUTINE copy


SUBROUTINE mutsin(Stivl, Width)
   USE hspf_scratch_cmuts, ONLY: datim, &
         delt, &
         filval, &
         ivl, &
         ivl1, &
         messu, &
         missfg, &
         mnfp, &
         msgfl, &
         mutfl, &
         mutno, &
         ncurv, &
         nday, &
         ndays, &
         nlines, &
         nmn, &
         npt, &
         pivl, &
         pivlno, &
         ptfp, &
         stfg, &
         val
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read a sequential input file containing multiple timeseries for
   !     use by HSPF-format of file is same as a HSPF PLOTFL

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - in inpad row
   !     WIDTH  - of inpad row

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION MUTSIN2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: chkdat, dum1, dum2, dum3, dum4, dum5, dum6, edum, idelt, n, nc, pyrend, sclu, sgrp
   CHARACTER(1), DIMENSION(80) :: ebuff
   INTEGER, DIMENSION(5) :: exdat, seqdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, exdate, omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IVl = Stivl - 1
   IVl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))
   sclu = 370

   IF (STfg == 1) THEN
      !       start of run
      STfg = 0
      edum = 0

      IF (NLines > 0) THEN
         !         skip n lines at beginning of mutfl
         DO n = 1, NLines
            READ(MUtfl, 99001, END=10)

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(1X)
            CYCLE
            !             error - end of file reached before data found
            10 CALL omsti(MUtno)
            CALL omsti(MUtfl)
            sgrp = 2
            CALL omsg(MEssu, MSgfl, sclu, sgrp, edum)
         END DO
      END IF

      !       read first line from mutfl into val(*) to get in pt val stuff
      READ(MUtfl, 99002, ERR=50, END=100) seqdat, (VAl(n), n = 1, NCurv)
      GOTO 200
      !         error - format incorrect for first data line in mutfl
      50 BACKSPACE MUtfl
      READ(MUtfl, 99003) ebuff
      CALL omsti(MUtno)
      CALL omsti(MUtfl)
      n = 80
      CALL omstc(n, ebuff)
      sgrp = 3
      CALL omsg(MEssu, MSgfl, sclu, sgrp, edum)
      GOTO 200
      !         error - end of file reached at first data line in mutfl
      100 CALL omsti(MUtno)
      CALL omsti(MUtfl)
      sgrp = 4
      CALL omsg(MEssu, MSgfl, sclu, sgrp, edum)
   END IF

   200 IF ((Stivl == 1) .AND. (NPt > 0)) THEN
      !       put values from val(*) into inpad for all point valued timsers
      nc = 0
      DO n = 1, NPt
         nc = nc + 1
         !           put value of pad
         IF (PTfp(n) >= 1) PAd(PTfp(n) + IVl1) = VAl(nc)
      END DO
   END IF

   !     time loop
   DO IVl = Stivl, Width + Stivl - 1
      IVl1 = IVl1 + 1
      !       increment date/time
      CALL addtim(idelt, NDay, PIvl, pyrend, DAtim, PIvlno, NDays, dum1, dum2, dum3, dum4, dum5, &
            & dum6)

      !       get date/time to external format
      CALL exdate(DAtim, exdat)

      250 READ(MUtfl, 99002, ERR=300, END=350) seqdat, (VAl(n), n = 1, NCurv)
      GOTO 400
      !           error - format incorrect in mutfl
      300 BACKSPACE MUtfl
      READ(MUtfl, 99003) ebuff
      CALL omsti(MUtno)
      CALL omsti(MUtfl)
      CALL omsti(exdat(1))
      CALL omsti(exdat(2))
      CALL omsti(exdat(3))
      CALL omsti(exdat(4))
      CALL omsti(exdat(5))
      n = 80
      CALL omstc(n, ebuff)
      sgrp = 5
      CALL omsg(MEssu, MSgfl, sclu, sgrp, edum)
      GOTO 400
      !           error - end of file reached
      350 CALL omsti(MUtno)
      CALL omsti(MUtfl)
      CALL omsti(exdat(1))
      CALL omsti(exdat(2))
      CALL omsti(exdat(3))
      CALL omsti(exdat(4))
      CALL omsti(exdat(5))
      sgrp = 6
      CALL omsg(MEssu, MSgfl, sclu, sgrp, edum)

      !         check date
      400 IF (exdat(1) == seqdat(1) .AND. exdat(2) == seqdat(2) .AND. exdat(3) == seqdat(3) .AND. &
            exdat(4) &
            & == seqdat(4) .AND. exdat(5) == seqdat(5)) THEN
         !           dates are equal
         chkdat = 0
      ELSE IF (exdat(1) < seqdat(1) .OR. (exdat(1) == seqdat(1) .AND. exdat(2) < seqdat(2)) .OR. &
               & (exdat(1) == seqdat(1) .AND. exdat(2) == seqdat(2) .AND. exdat(3) < seqdat(3)) &
               .OR. &
               & (exdat(1) == seqdat(1) .AND. exdat(2) == seqdat(2) .AND. exdat(3) == seqdat(3) &
               .AND. &
               & exdat(4) < seqdat(4)) .OR. (exdat(1) == seqdat(1) .AND. exdat(2) == seqdat(2) &
               .AND. &
               & exdat(3) == seqdat(3) .AND. exdat(4) == seqdat(4) .AND. exdat(5) < seqdat(5))) THEN
         !           date from file is greater than internal one
         chkdat = 1
      ELSE
         !           date from file is less than internal date
         chkdat = -1
      END IF
      !         loop back to read next date from file
      IF (chkdat == -1) GOTO 250

      IF (chkdat == 1) THEN
         !         values missing from file
         IF (MIssfg/=0) THEN
            !           fill missing value
            BACKSPACE MUtfl
            IF (MIssfg/=3) THEN
               DO n = 1, NCurv
                  VAl(n) = FIlval
               END DO
            END IF
         ELSE
            !           bad date-print error and quit
            CALL omsti(MUtno)
            CALL omsti(MUtfl)
            CALL omsti(seqdat(1))
            CALL omsti(seqdat(2))
            CALL omsti(seqdat(3))
            CALL omsti(seqdat(4))
            CALL omsti(seqdat(5))
            CALL omsti(exdat(1))
            CALL omsti(exdat(2))
            CALL omsti(exdat(3))
            CALL omsti(exdat(4))
            CALL omsti(exdat(5))
            sgrp = 1
            CALL omsg(MEssu, MSgfl, sclu, sgrp, edum)
         END IF
      END IF

      nc = 0

      IF (NPt > 0) THEN
         !         process point data
         DO n = 1, NPt
            nc = nc + 1
            IF (PTfp(n) >= 1) PAd(PTfp(n) + IVl1) = VAl(nc)
         END DO
      END IF

      IF (NMn > 0) THEN
         !         process mean data
         DO n = 1, NMn
            nc = nc + 1
            IF (MNfp(n) >= 1) PAd(MNfp(n) + IVl1) = VAl(nc)
         END DO
      END IF
   END DO
   99002 FORMAT(5X, i5, 4I3, 20(g14.0))
   99003 FORMAT(80A1)

END SUBROUTINE mutsin


SUBROUTINE hdispl(Stivl, Width, Lstcal)
   USE hspf_scratch_cdisp, ONLY: a, &
         b, &
         blankr, &
         daspan, &
         data, &
         datim, &
         day, &
         dayfg, &
         delt, &
         dyval, &
         edayfg, &
         emonfg, &
         epyrfg, &
         file1, &
         file2, &
         fmt1, &
         fmt2, &
         fmt3, &
         fmt4, &
         fmt5, &
         hr, &
         hrfg, &
         hrspan, &
         ifp, &
         ivl, &
         ivl1, &
         ivlday, &
         min, &
         mnspan, &
         mon, &
         months, &
         nday, &
         ndays, &
         nivl, &
         nxtmon, &
         pdelt, &
         pivl, &
         pivlno, &
         pshfg, &
         pyrend, &
         pyrfg, &
         stval, &
         thrsh1, &
         title, &
         tran, &
         trncod
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     display a time series in tabular form

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Lstcal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - in inpad row
   !     WIDTH  - of inpad row
   !     LSTCAL - flag indicating last interval of run

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION DISPLY2 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: col, dpivl, i, idelt, j, k, ndate, nrows
   REAL :: val

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, shdisp, trans, yrdisp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IVl = Stivl - 1
   IVl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))

   !     dummy pivl, so pivlno can't overflow in subroutine addtim
   dpivl = 999

   !     time loop
   DO IVl = Stivl, Width + Stivl - 1
      IVl1 = IVl1 + 1
      !       increment time and set time-related flags
      CALL addtim(idelt, NDay, dpivl, PYrend, DAtim, PIvlno, NDays, NXtmon, HRfg, DAyfg, EDayfg, &
            & EMonfg, EPyrfg)

      IF (IFp >= 1) THEN
         !         get and linearly transform the data
         val = A * PAd(IFp + IVl1) + B
      ELSE
         val = 0.0
      END IF

      IF (PShfg > 0) THEN
         !         determine element of data(*,*) with which we are now working
         IF (PShfg == 1) THEN
            i = ((MIn - 1) / PDelt) + 1
            j = HR
         ELSE
            i = (((HR - 1) * 60 + MIn - 1) / PDelt) + 1
            j = DAy
         END IF
         CALL trans(TRncod, PIvl, val, DAta(i, j))
      END IF

      IF (PYrfg > 0) THEN
         !         transform data to annual summary (daily) interval
         k = MOn - PYrend
         IF (k <= 0) THEN
            col = k + 12
         ELSE
            col = k
         END IF
         CALL trans(TRncod, IVlday, val, DYval(DAy, col))
      END IF

      IF (EDayfg == 1) THEN
         !         last interval in the day
         IF (PShfg == 1) THEN
            ndate = 3
            nrows = 24
            CALL shdisp(HRspan, DAspan, ndate, nrows, FIle1, TItle, DAtim, PDelt, TRan, NIvl, &
                  & TRncod, FMt1, STval, THrsh1, DAta)
         END IF

         IF (EMonfg == 1) THEN
            !           last interval in the month
            IF (PShfg == 2) THEN
               ndate = 2
               nrows = NDays
               CALL shdisp(DAspan, MNspan, ndate, nrows, FIle1, TItle, DAtim, PDelt, TRan, NIvl, &
                     & TRncod, FMt1, STval, THrsh1, DAta)
            END IF

            IF (EPyrfg == 1) THEN
               !             last interval in printout year
               IF (PYrfg == 1) THEN
                  ndate = 2
                  CALL yrdisp(ndate, FIle2, TItle, DAtim, TRan, TRncod, PYrend, FMt2, FMt3, FMt4, &
                        & FMt5, STval, MOnths, NDay, BLankr, DYval)
               END IF
            END IF
         END IF
      END IF
   END DO

   IF (Lstcal == 1) THEN
      !       this is the end of the run, dump any partly completed tables
      IF (PShfg > 0) THEN
         IF (PShfg == 1) THEN
            IF (EDayfg/=1) THEN
               ndate = 3
               nrows = 24
               CALL shdisp(HRspan, DAspan, ndate, nrows, FIle1, TItle, DAtim, PDelt, TRan, NIvl, &
                     & TRncod, FMt1, STval, THrsh1, DAta)
            END IF
         ELSE IF (EMonfg/=1) THEN
            ndate = 2
            nrows = NDays
            CALL shdisp(DAspan, MNspan, ndate, nrows, FIle1, TItle, DAtim, PDelt, TRan, NIvl, &
                  & TRncod, FMt1, STval, THrsh1, DAta)
         END IF
      END IF

      IF (PYrfg == 1) THEN
         IF (EPyrfg/=1) THEN
            ndate = 2
            CALL yrdisp(ndate, FIle2, TItle, DAtim, TRan, TRncod, PYrend, FMt2, FMt3, FMt4, FMt5, &
                  & STval, MOnths, NDay, BLankr, DYval)
         END IF
      END IF
   END IF

END SUBROUTINE hdispl


SUBROUTINE shdisp(Span1, Span2, Ndate, Nrows, File1, Title, Datim, Pdelt, Tran, Nivl, Trncod, &
      & Fmt1, Stval, Thrsh1, Data)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     produce a short-span data summary

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(2) :: Span1
   INTEGER, INTENT(IN), DIMENSION(2) :: Span2
   INTEGER, INTENT(IN) :: Ndate
   INTEGER, INTENT(IN) :: Nrows
   INTEGER, INTENT(IN) :: File1
   INTEGER, INTENT(IN), DIMENSION(7) :: Title
   INTEGER, INTENT(IN), DIMENSION(Ndate) :: Datim
   INTEGER, INTENT(IN) :: Pdelt
   INTEGER, INTENT(IN), DIMENSION(1) :: Tran
   INTEGER, INTENT(IN) :: Nivl
   INTEGER, INTENT(IN) :: Trncod
   INTEGER, INTENT(IN), DIMENSION(16) :: Fmt1
   REAL, INTENT(IN) :: Stval
   REAL, INTENT(IN) :: Thrsh1
   REAL, INTENT(INOUT), DIMENSION(60, 31) :: Data

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SPAN1  - ???
   !     SPAN2  - ???
   !     NDATE  - ???
   !     NROWS  - ???
   !     FILE1  - ???
   !     TITLE  - ???
   !     DATIM  - date and time of day
   !     PDELT  - ???
   !     TRAN   - ???
   !     NIVL   - ???
   !     TRNCOD - ???
   !     FMT1   - ???
   !     STVAL  - ???
   !     THRSH1 - ???
   !     DATA   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4), DIMENSION(16) :: fmtdum
   INTEGER :: i, i5, j, k, pfg
   REAL, DIMENSION(31) :: rowv
   REAL :: tabv

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL aggreg

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i5 = 5
   pfg = 0

   DO i = 1, Nrows
      !       aggregate values to the hour or day level
      CALL aggreg(Data(1, i), Nivl, Stval, Trncod, rowv(i))
      !         print the row
      IF (rowv(i) > Thrsh1) pfg = 1
   END DO

   !     get day or month value
   CALL aggreg(rowv(1), Nrows, Stval, Trncod, tabv)
   IF (pfg == 1) THEN
      !       display if any row greater than threshold
      WRITE(File1, 99001) Title

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT("1", /, 41X, 8A4)
      WRITE(File1, 99002) Span2, Datim
      99002 FORMAT(/, 41X, "Summary for ", a4, a2, " ", i4, 2("/", i2))
      WRITE(File1, 99003) Pdelt
      99003 FORMAT(/, 41X, "Data interval: ", i5, " mins")
      WRITE(File1, 99004) Span1, Tran(1)
      99004 FORMAT(/, 4X, a4, a2, 5X, a4, 22X, "Interval Number ")
      WRITE(File1, 99005)(i, i = 1, Nivl)
      WRITE(File1, 99005)

      DO i = 1, 16
         WRITE(fmtdum(i), "(A4)") Fmt1(i)
      END DO

      DO i = 1, Nrows
         IF (rowv(i) > Thrsh1) THEN
            !           row above threshold, display it
            IF (Pdelt < 60) THEN
               !             for an hourly row value, label with 0 through 23
               k = i - 1
            ELSE
               k = i
            END IF
            WRITE(File1, fmtdum) k, rowv(i), (Data(j, i), j = 1, Nivl)
            !             blank line every 5 rows
            IF (mod(i, i5) == 0) WRITE(File1, 99005)
         END IF
      END DO

      WRITE(File1, 99006) Span2, Tran(1), tabv
      99006 FORMAT(" ", a4, a2, " ", a4, ":", 1PE12.5)
   END IF

   !     reset values in the table to starting value
   DO i = 1, 31
      DO j = 1, 60
         Data(j, i) = Stval
      END DO
   END DO
   99005 FORMAT(5(" ", 24X, 12I8, /))

END SUBROUTINE shdisp


SUBROUTINE aggreg(Dat, N, Stval, Trncod, Datnew)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     aggregate an array of data to a larger interval

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Dat
   INTEGER, INTENT(IN) :: N
   REAL, INTENT(IN) :: Stval
   INTEGER, INTENT(IN) :: Trncod
   REAL, INTENT(INOUT) :: Datnew
   DIMENSION Dat(N)

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DAT    - ???
   !     N      - ???
   !     STVAL  - ???
   !     TRNCOD - ???
   !     DATNEW - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize accumulator
   Datnew = Stval

   !     casentry trncod
   SELECT CASE (Trncod)
   CASE (1)
   CASE (2)

      !       case 2      aver
      DO i = 1, N
         Datnew = Datnew + Dat(i)
      END DO
      Datnew = Datnew / N
      RETURN
   CASE (3)

      !       case 3      max
      DO i = 1, N
         Datnew = max(Datnew, Dat(i))
      END DO
      RETURN
   CASE (4)

      !       case 4      min
      DO i = 1, N
         Datnew = min(Datnew, Dat(i))
      END DO
      RETURN
   CASE (5)

      !       case 5      last
      Datnew = Dat(N)
      RETURN
   END SELECT

   !       case 1      sum
   DO i = 1, N
      Datnew = Datnew + Dat(i)
   END DO

   !       endcase

END SUBROUTINE aggreg


SUBROUTINE trans(Trncod, Nivls, Val, Dval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     transform data from basic interval to display interval

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Trncod
   INTEGER, INTENT(IN) :: Nivls
   REAL, INTENT(IN) :: Val
   REAL, INTENT(INOUT) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TRNCOD - ???
   !     NIVLS  - ???
   !     VAL    - ???
   !     DVAL   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Trncod == 1) THEN
      !       case 1    sum
      Dval = Dval + Val
   ELSE IF (Trncod == 2) THEN
      !       case 2    aver
      Dval = Dval + (Val / Nivls)
   ELSE IF (Trncod == 3) THEN
      !       case 3    max
      Dval = max(Dval, Val)
   ELSE IF (Trncod == 4) THEN
      !       case 4    min
      Dval = min(Dval, Val)
   ELSE IF (Trncod == 5) THEN
      !       case 5    last
      Dval = Val
   ELSE IF (Trncod == 6) THEN
      !       case 1    pct - treat as sum
      Dval = Dval + Val
   END IF

END SUBROUTINE trans


!     4.2(13).3

SUBROUTINE yrdisp(Ndate, File2, Title, Datim, Tran, Trncod, Pyrend, Fmt2, Fmt3, Fmt4, Fmt5, Stval, &
      & Months, Nday, Blankr, Dyval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     produce a long-span (yearly) data summary

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndate
   INTEGER, INTENT(IN) :: File2
   INTEGER, INTENT(IN), DIMENSION(7) :: Title
   INTEGER, INTENT(IN), DIMENSION(Ndate) :: Datim
   INTEGER, INTENT(IN), DIMENSION(1) :: Tran
   INTEGER, INTENT(IN) :: Trncod
   INTEGER, INTENT(IN) :: Pyrend
   INTEGER, INTENT(IN), DIMENSION(30) :: Fmt2
   INTEGER, INTENT(IN), DIMENSION(30) :: Fmt3
   INTEGER, INTENT(IN), DIMENSION(30) :: Fmt4
   INTEGER, INTENT(IN), DIMENSION(30) :: Fmt5
   REAL, INTENT(IN) :: Stval
   INTEGER, INTENT(IN), DIMENSION(2, 12) :: Months
   INTEGER, INTENT(IN), DIMENSION(12) :: Nday
   REAL, INTENT(IN) :: Blankr
   REAL, INTENT(INOUT), DIMENSION(31, 12) :: Dyval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDATE  - ???
   !     FILE2  - ???
   !     TITLE  - ???
   !     DATIM  - date and time of day
   !     TRAN   - ???
   !     TRNCOD - ???
   !     PYREND - ???
   !     FMT2   - ???
   !     FMT3   - ???
   !     FMT4   - ???
   !     FMT5   - ???
   !     STVAL  - ???
   !     MONTHS - ???
   !     NDAY   - ???
   !     BLANKR - ???
   !     DYVAL  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: col, da, feb, febcol, febday, febyr, i, i5, j, k, mo, nda4, nmo4, y, yr
   CHARACTER(4), DIMENSION(30) :: fmtdum
   REAL, DIMENSION(12) :: moval
   REAL :: yrval

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL aggreg, setvec

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i5 = 5

   WRITE(File2, 99001) Title

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT("1", /////, 37X, 8A4)
   WRITE(File2, 99002) Datim
   99002 FORMAT(/, 26X, "Annual data display: Summary for period ending ", i4, "/", i2)
   WRITE(File2, 99003) Months
   99003 FORMAT(/, 4X, "Day ", 2X, 24A4)
   !     write a blank line
   WRITE(File2, 99004)
   yr = Datim(1)

   DO i = 1, 30
      WRITE(fmtdum(i), "(A4)") Fmt2(i)
   END DO

   !     write out data for first 25 days, in 5 groups of 5
   DO da = 1, 25
      WRITE(File2, fmtdum) da, (Dyval(da, j), j = 1, 12)
      IF (mod(da, i5) == 0) WRITE(File2, 99004)
   END DO

   !     find out how many days there were in february
   k = 2 - Pyrend
   IF (k > 0) THEN
      febyr = yr - 1
      febcol = k
   ELSE
      febyr = yr
      febcol = k + 12
   END IF

   feb = 2
   febday = daymnh(febyr, feb, Nday)
   DO da = 26, febday
      WRITE(File2, fmtdum) da, (Dyval(da, j), j = 1, 12)
   END DO

   !     take care of feb 29
   k = febday + 1
   IF (febday == 28) Dyval(29, febcol) = Blankr

   DO i = 1, 30
      WRITE(fmtdum(i), "(A4)") Fmt3(i)
   END DO

   DO da = k, 30
      WRITE(File2, fmtdum) da, (Dyval(da, j), j = 1, 12)
   END DO

   DO i = 1, 30
      WRITE(fmtdum(i), "(A4)") Fmt4(i)
   END DO

   da = 31
   WRITE(File2, fmtdum) da, (Dyval(da, j), j = 1, 12)

   !     aggregate data for each month of the printout year, print
   !     monthly values and reset to initial values
   DO col = 1, 12
      k = col + Pyrend
      IF (k > 12) THEN
         mo = k - 12
         y = yr
      ELSE
         mo = k
         y = yr - 1
      END IF

      nda4 = daymnh(y, mo, Nday)
      CALL aggreg(Dyval(1, col), nda4, Stval, Trncod, moval(col))
      !       reset
      CALL setvec(nda4, Stval, Dyval(1, col))
      !       reset feb 29 as well, regardless of year
      IF (nda4 == 28 .OR. nda4 == 29) Dyval(29, col) = Stval
   END DO

   DO i = 1, 30
      WRITE(fmtdum(i), "(A4)") Fmt5(i)
   END DO

   WRITE(File2, fmtdum) Tran(1), moval

   !     aggregate to the yearly level and printout
   nmo4 = 12
   CALL aggreg(moval, nmo4, Stval, Trncod, yrval)
   WRITE(File2, 99005) Tran(1), yrval
   99005 FORMAT(/, "  ", a4, " of monthly values ", 1PE12.5)
   99004 FORMAT(" ")

END SUBROUTINE yrdisp


!     4.2(15)

SUBROUTINE gener(Stivl, Width)
   USE hspf_scratch_cgene, ONLY: datim, &
         delt, &
         dsfp1, &
         dsfp2, &
         dsfp3, &
         genrno, &
         ivl, &
         ivl1, &
         k, &
         messu, &
         msgfl, &
         nday, &
         ndays, &
         nterms, &
         nts, &
         opcode, &
         spafp, &
         spaknd, &
         spivl, &
         spnund, &
         spopno, &
         spout, &
         sum
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     perform transgeneration

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - in inpad row
   !     WIDTH  - of inpad row

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GENER2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: opfgnm, optyp
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dum1, dum2, dum3, dum4, dum5, dum6, i, idelt, its, l1, l12, pivlno
   REAL, DIMENSION(20) :: result, valone, valtwo
   INTEGER, DIMENSION(20) :: undf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp, opfgnm/"GENER ", "OPCODE"/

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, hreqts, specl, upquan

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IVl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))
   pivlno = 0
   l1 = 1
   l12 = 12

   !     time loop
   DO IVl = Stivl, Width + Stivl - 1
      IVl1 = IVl1 + 1
      SPivl = SPivl + 1

      !       increment date/time
      CALL addtim(idelt, NDay, l1, l12, DAtim, pivlno, NDays, dum1, dum2, dum3, dum4, dum5, dum6)

      !         special actions are being taken and there is at least one left
      IF (SPafp > 0 .AND. SPafp <= SPaknd) CALL specl(optyp, GEnrno, SPaknd, SPopno, DAtim, MEssu, &
            & MSgfl, SPivl, SPout, SPnund, SPafp)

      IF (OPcode == 24) THEN
         !         no input timeseries required
         DO i = 1, 20
            undf(i) = 0
         END DO
      ELSE
         !         check to see if timeseries are available and have defined values
         DO its = 1, NTs
            !            REQFG= 6
            !            TSNAM= 'ONE   '
            !            CALL HREQTS (DSFP1(ITS),IVL1,REQFG,MESSU,MSGFL,DATIM,OPTYP,
            !     I                   GENRNO,TSNAM,TSSUB,DUMNAM,DUMNAM,OPFGNM,OPCODE,
            !     O                   VALONE(ITS))
            IF (DSfp1(its) >= 1) THEN
               valone(its) = PAd(DSfp1(its) + IVl1)
            ELSE
               valone(its) = -1.0E30
            END IF
            IF (valone(its) <= -1.0E29) THEN
               !             undefined value for first operand
               undf(its) = 1
               !             first operand is defined
            ELSE IF ((OPcode >= 16) .AND. (OPcode <= 23)) THEN
               !               operator is binary
               !               REQFG= 6
               !               TSNAM= 'TWO   '
               !                CALL HREQTS (DSFP2(ITS),IVL1,REQFG,MESSU,MSGFL,DATIM,
               !     I                       OPTYP,GENRNO,TSNAM,TSSUB,DUMNAM,DUMNAM,
               !     I                       OPFGNM,OPCODE,
               !     O                       VALTWO(ITS))
               IF (DSfp2(its) >= 1) THEN
                  valtwo(its) = PAd(DSfp2(its) + IVl1)
               ELSE
                  valtwo(its) = -1.0E30
               END IF
               IF (valtwo(its) <= -1.0E29) THEN
                  !                 undefined value for second operand
                  undf(its) = 1
               ELSE
                  !                 second operand is defined
                  undf(its) = 0
               END IF
            ELSE
               !               no second operator, so all are defined
               undf(its) = 0
            END IF
         END DO
      END IF

      DO its = 1, NTs
         IF (undf(its) == 0) THEN
            result(its) = -1.0E30
            !           casentry opcode
            SELECT CASE (OPcode)
            CASE (1)
            CASE (2)
               !             case 2: c= sqrt(a)
               IF (valone(its) >= 0) result(its) = sqrt(valone(its))
               GOTO 20
            CASE (3)
               !             case 3: c= trunc(a)
               result(its) = aint(valone(its))
               GOTO 20
            CASE (4)
               !             case 4: c= ceil(a)
               result(its) = aint(valone(its))
               !               if (result.ne.VALONE.and.VALONE.gt.0)
               !    $            result= result+ 1
               IF ((abs(result(its) - valone(its))) > 1.0E-5 .AND. valone(its) > 0.0) result(its) &
                     & = result(its) + 1.0
               GOTO 20
            CASE (5)
               !             case 5: c= floor(a)
               result(its) = aint(valone(its))
               !               if (result.ne.VALONE.and.VALONE.lt.0)
               !    $            result= result- 1
               IF ((abs(result(its) - valone(its))) > 1.0E-5 .AND. valone(its) < 0.0) result(its) &
                     & = result(its) - 1.0
               GOTO 20
            CASE (6)
               !             case 6: c= ln(a)
               IF (valone(its) > 0) result(its) = log(valone(its))
               GOTO 20
            CASE (7)
               !             case 7: c= log10(a)
               IF (valone(its) > 0) result(its) = log10(valone(its))
               GOTO 20
            CASE (8)
               !             case 8: c= polynomial in a
               result(its) = K(1)
               IF (NTerms >= 2) THEN
                  !                 do rest of series
                  DO i = 2, NTerms
                     result(its) = result(its) + K(i) * valone(its)**(i - 1)
                  END DO
               END IF
               GOTO 20
            CASE (9)
               !             case 9: c= k**a
               !               if (k(1).ne.0.0.or.VALONE.gt.0.0) result=k(1)**VALONE
               IF ((abs(K(1))) > 0.0 .OR. valone(its) > 0.0) result(its) = K(1)**valone(its)
               GOTO 20
            CASE (10)
               !             case 10: c= a**k
               !               if (VALONE.ne.0.0.or.k(1).gt.0.0) result=VALONE**k(1)
               IF ((abs(valone(its))) > 0.0 .OR. K(1) > 0.0) result(its) = valone(its)**K(1)
               GOTO 20
            CASE (11)
               !             case 11: c= a+k
               result(its) = valone(its) + K(1)
               GOTO 20
            CASE (12)
               !             case 12: c= sin(k)
               result(its) = sin(valone(its))
               GOTO 20
            CASE (13)
               !             case 13: c= cos(k)
               result(its) = cos(valone(its))
               GOTO 20
            CASE (14)
               !             case 14: c= tan(k)
               result(its) = tan(valone(its))
               GOTO 20
            CASE (15)
               !             case 15: c= cum(a)
               result(its) = SUm(its) + valone(its)
               SUm(its) = result(its)
               GOTO 20
            CASE (16)
               !             case 16: c= a+b
               result(its) = valone(its) + valtwo(its)
               GOTO 20
            CASE (17)
               !             case 17: c= a-b
               result(its) = valone(its) - valtwo(its)
               GOTO 20
            CASE (18)
               !             case 18: c= a*b
               result(its) = valone(its) * valtwo(its)
               GOTO 20
            CASE (19)
               !             case 19: c= a/b
               !               if (VALTWO.ne.0) result= VALONE/VALTWO
               IF ((abs(valtwo(its))) > 0.0) result(its) = valone(its) / valtwo(its)
               GOTO 20
            CASE (20)
               !             case 20: c= max(a,b)
               result(its) = valone(its)
               IF (valtwo(its) > result(its)) result(its) = valtwo(its)
               GOTO 20
            CASE (21)
               !             case 21: c= min(a,b)
               result(its) = valone(its)
               IF (valtwo(its) < result(its)) result(its) = valtwo(its)
               GOTO 20
            CASE (22)
               !             case 22: c= a**b
               !               if (VALONE.ne.0.0.or.VALTWO.gt.0.0)
               !    $            result=VALONE**VALTWO
               IF ((abs(valone(its))) > 0.0 .OR. valtwo(its) > 0.0) result(its) = valone(its) &
                     & **valtwo(its)
               GOTO 20
            CASE (23)
               !             case 23: c= cumulative departure of a below b
               result(its) = valone(its) - valtwo(its) - SUm(its)
               IF (result(its) < 0.0) THEN
                  SUm(its) = SUm(its) - valone(its) + valtwo(its)
                  result(its) = 0.0
               ELSE
                  SUm(its) = 0.0
               END IF
               GOTO 20
            CASE (24)
               !             case 24: c= k
               result(its) = K(1)
               GOTO 20
            CASE (25)
               !             case 25: c= max(a,k)
               result(its) = K(1)
               IF (valone(its) > result(its)) result(its) = valone(its)
               GOTO 20
            CASE (26)
               !             case 26: c= min(a,k)
               result(its) = K(1)
               IF (valone(its) < result(its)) result(its) = valone(its)
               GOTO 20
            END SELECT
            !             case 1: c= abs(a)
            result(its) = abs(valone(its))

            !           end case

         ELSE
            !           result is undefined
            result(its) = -1.0E30
         END IF

         20 IF (DSfp3(its) > 0) PAd(DSfp3(its) + IVl1) = result(its)
      END DO

      !       update pipes for user-defined variable quantities
      CALL upquan(SPivl, SPopno)

   END DO

END SUBROUTINE gener


!     4.2(12).1

SUBROUTINE pltagg(Datim, Ndays, Pyrend, Pivl, Idelt, Pivltm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate number of intervals in this month or year

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndays
   INTEGER, INTENT(IN) :: Pyrend
   INTEGER, INTENT(IN) :: Pivl
   INTEGER, INTENT(IN) :: Idelt
   INTEGER, INTENT(INOUT) :: Pivltm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATIM  - date and time of day
   !     NDAYS  - no. of days in this month
   !     PYREND - ???
   !     PIVL   - ???
   !     IDELT  - ???
   !     PIVLTM - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: tmptim

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymnh

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL diftim

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tmptim(4) = 24
   tmptim(5) = 60

   tmptim(1) = Datim(1)
   IF (Pivl == -1) THEN
      tmptim(2) = Datim(2)
   ELSE
      IF (Pyrend < Datim(2)) tmptim(1) = tmptim(1) + 1
      tmptim(2) = Pyrend
   END IF
   tmptim(3) = daymnh(tmptim(1), tmptim(2), Ndays)
   CALL diftim(Datim, tmptim, Ndays, Pivltm)
   !     check to see if we are at the end now
   IF (Pivltm <= 0) THEN
      !       yes, find next end
      IF (Pivl/=-1) THEN
         tmptim(1) = tmptim(1) + 1
      ELSE
         tmptim(2) = tmptim(2) + 1
         IF (tmptim(2) == 13) THEN
            tmptim(1) = tmptim(1) + 1
            tmptim(2) = 1
         END IF
      END IF
      tmptim(3) = daymnh(tmptim(1), tmptim(2), Ndays)
      CALL diftim(Datim, tmptim, Ndays, Pivltm)
   END IF
   Pivltm = Pivltm / Idelt

END SUBROUTINE pltagg


!     4.2(12)

SUBROUTINE pltgen(Stivl, Width, Lstcal)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_cpltg, ONLY: code, &
         currec, &
         cuvdat, &
         datim, &
         delt, &
         ivl, &
         ivl1, &
         ivlin, &
         lablfg, &
         messu, &
         mnfp, &
         msgfl, &
         ncurv, &
         nday, &
         ndays, &
         nmn, &
         npt, &
         pivl, &
         pivlno, &
         pivltm, &
         plotfl, &
         pltflg, &
         pltno, &
         ptfp, &
         pyrend, &
         spafp, &
         spaknd, &
         spivl, &
         spnund, &
         spopno, &
         spout, &
         stfg, &
         thresh, &
         title, &
         typefg, &
         val, &
         ylabl, &
         ymax, &
         ymin
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Prepare a set of point- and/or mean-valued time series for
   !     display on an incremental plotter

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Lstcal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - in inpad row
   !     WIDTH  - of inpad row
   !     LSTCAL - flag indicating last interval of run

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION PLTGEN2 + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(5), SAVE :: nuledt, nulsdt
   CHARACTER(6), SAVE :: optyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dum1, dum2, dum3, dum4, emonfg, epyrfg, errflg, i, idelt, n, nblnk, nc, pdelt, &
         & pltnow, sclu, sgrp, trncod
   REAL(KIND=REAL64) :: dyfrac, jtime
   INTEGER, DIMENSION(6) :: exdat
   REAL :: valnow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA optyp/"PLTGEN"/
   DATA nulsdt, nuledt/1859, 1, 1, 0, 0, 1859, 1, 3, 0, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, exdate, mjdate, omsg, omsti, pltagg, specl, timcvt, trans, upquan, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     Record length of plotfiles

   !       #curves     lrecl
   !          1          80 (36)
   !          2          80 (50)
   !          3          80 (64)
   !          4          80 (78)
   !          5          92
   !          6         106
   !          7         120
   !          8         134
   !          9         148
   !         10         162
   !         11         176
   !         12         190
   !         13         204
   !         14         218
   !         15         232
   !         16         246
   !         17         260
   !         18         274
   !         19         288
   !         20         302

   IVl = Stivl - 1
   IVl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))

   IF (STfg == 1) THEN
      !       start of run
      STfg = 0
      errflg = 0
      sclu = 370

      !       check for missing input time series
      DO n = 1, NPt
         IF (PTfp(n) < 1) THEN
            !           error - missing an input point time series
            CALL omsti(PLtno)
            CALL omsti(NPt)
            CALL omsti(n)
            sgrp = 11
            CALL omsg(MEssu, MSgfl, sclu, sgrp, errflg)
         END IF
      END DO
      DO n = 1, NMn
         IF (MNfp(n) < 1) THEN
            !           error - missing an input mean time series
            CALL omsti(PLtno)
            CALL omsti(NMn)
            CALL omsti(n)
            sgrp = 12
            CALL omsg(MEssu, MSgfl, sclu, sgrp, errflg)
         END IF
      END DO
      IF (errflg > 0) THEN
         !         error - at least one missing time series: stop run
         i = 0
         CALL omsti(PLtno)
         sgrp = 13
         CALL omsg(MEssu, MSgfl, sclu, sgrp, i)
      END IF

      !       write file header

      IF (TYpefg == 1) THEN
         !         formal pltgen format
         !         write labeling and scaling info to the plot file plotfl
         !         exact format is given on the printout design sheet

         pdelt = idelt * PIvl
         !           monthly or annual plotfile
         IF (PIvl < 0) pdelt = PIvl
         WRITE(PLotfl, 99001) COde, COde, pdelt, PYrend, COde, NPt, NMn, NCurv

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(a4, 1X, "HSPF FILE FOR DRIVING SEPARATE PLOT PROGRAM", /, a4, 1X, &
               &"Time interval:", i5, " mins", 10X, "Last month in printout year:", i3, /, a4, &
               & 1X, "No. of curves plotted:  Point-valued:", i3, "   Mean-valued:", i3, &
               &"   Total", i3)

         IF (PIvl > 0) THEN
            !           normal plot file
            WRITE(PLotfl, 99002) COde, LAblfg, PIvl, idelt
            99002 FORMAT(a4, 1X, "Label flag:", i3, 10X, "Pivl:", i5, 10X, "Idelt:", i5)
         ELSE IF (PIvl == -1) THEN
            !           monthly plot file
            WRITE(PLotfl, 99003) COde, LAblfg, idelt
            99003 FORMAT(a4, 1X, "Label flag:", i3, 10X, "Pivl:", 5X, "Month", 5X, "Idelt:", i5)
         ELSE IF (PIvl == -2) THEN
            !           annual plot file
            WRITE(PLotfl, 99004) COde, LAblfg, idelt
            99004 FORMAT(a4, 1X, "Label flag:", i3, 10X, "Pivl:", 5X, "Year ", 5X, "Idelt:", i5)
         END IF

         WRITE(PLotfl, 99005) COde, TItle, COde, YLabl, COde, YMin, THresh, COde, YMax, COde, &
               & IVlin
         99005 FORMAT(a4, 1X, "Plot title:   ", 10A4, /, a4, 1X, "Y-axis label: ", 5A4, /, a4, 1X, &
               &"Scale info:  Ymin: ", g12.5, 10X, " Threshold:", g12.5, /, a4, 1X, &
               &"             Ymax: ", g12.5, /, a4, 1X, "             Time: ", g12.5, &
               &" intervals/inch")

         WRITE(PLotfl, 99006) COde, COde
         99006 FORMAT(a4, 1X, "Data for each curve (Point-valued first,", " then mean-valued):", /,&
               a4, &
               & 1X, "Label                   LINTYP     INTEQ", &
               "    COLCOD      TRAN   TRANCOD")
         DO n = 1, NCurv
            WRITE(PLotfl, 99007) COde, (CUvdat(i, n), i = 1, 9)
            99007 FORMAT(a4, 1X, 4A4, 4X, 3I10, 6X, a4, i10)
         END DO

         IF (NCurv < 10) THEN
            nblnk = 10 - NCurv
            DO n = 1, nblnk
               WRITE(PLotfl, 99008) COde
               99008 FORMAT(a4)
            END DO
         END IF

         !         write heading that goes immed above time series data
         WRITE(PLotfl, 99009) COde, COde, COde, COde
         99009 FORMAT(a4, 1X, "Time series (pt-valued, then mean-valued):", /, a4, /, a4, 1X, &
               &"Date/time                      Values", /, a4)

         !         handle the initial points

         !         get date/time to external format
         CALL exdate(DAtim, exdat)

         !         assemble the values to be written in the first record
         nc = 0
         IF (NPt > 0) THEN
            DO n = 1, NPt
               nc = nc + 1
               VAl(nc) = PAd(PTfp(n) + 1)
            END DO
         END IF

         !         initial value for a mean-valued time series is meaningless
         IF (NMn > 0) THEN
            DO n = 1, NMn
               nc = nc + 1
               VAl(nc) = -1.0E30
            END DO
         END IF

         !           no initial values when special actions are being used
         !           to turn on plotfile
         IF (SPafp > 0) PLtflg = 0
         !           write initial values
         IF (PLtflg/=0) WRITE(PLotfl, 99010) COde, (exdat(n), n = 1, 5), (VAl(n), n = 1, nc)
      ELSE IF (TYpefg == 2 .OR. TYpefg == 4) THEN
         !         header for feq dtsf format written by ppltgn

         !         set number of curves
         nc = NMn
      ELSE IF (TYpefg == 3) THEN
         !         write header for feq ptsf format

         !         write code indicating flow time series
         WRITE(PLotfl) 4

         !         write null event
         valnow = 0.0
         CALL mjdate(nulsdt, jtime, dyfrac)
         WRITE(PLotfl) jtime, valnow
         CALL mjdate(nuledt, jtime, dyfrac)
         WRITE(PLotfl) jtime, valnow

         !         write initial value
         VAl(1) = PAd(PTfp(1) + 1)
         CALL exdate(DAtim, exdat)
         CALL mjdate(exdat, jtime, dyfrac)
         WRITE(PLotfl) jtime, VAl(1)

         !         set number of curves
         nc = 1
      END IF

      !       reset val
      DO n = 1, nc
         trncod = CUvdat(9, n)
         !         caseentry trncod
         SELECT CASE (trncod)
         CASE (1)
         CASE (2)
         CASE (3)
            !         case 3 max
            VAl(n) = -1.0E30
            CYCLE
         CASE (4)
            !         case 4 min
            VAl(n) = 1.0E30
            CYCLE
         CASE (5)
         END SELECT
         !         case 1,2 and 5 sum,aver,last
         VAl(n) = 0.0
         !         endcase
         !       end loop
      END DO

      IF (PIvl <= 0) THEN
         !         determine how many intervals this month or year
         CALL pltagg(DAtim, NDay, PYrend, PIvl, idelt, PIvltm)
      ELSE
         !         number of intervals input by user
         PIvltm = PIvl
      END IF
   END IF

   !     time loop
   DO IVl = Stivl, Width + Stivl - 1
      IVl1 = IVl1 + 1
      SPivl = SPivl + 1

      !         special actions are being taken and there is at least one left
      IF ((SPafp > 0) .AND. (SPafp <= SPaknd)) CALL specl(optyp, PLtno, SPaknd, SPopno, DAtim, &
            & MEssu, MSgfl, SPivl, SPout, SPnund, SPafp)

      !       increment date/time
      CALL addtim(idelt, NDay, PIvltm, PYrend, DAtim, PIvlno, NDays, dum1, dum2, dum3, dum4, &
            & emonfg, epyrfg)

      IF (TYpefg >= 2) THEN
         !         dtsf or ptsf - need modified julian date
         CALL exdate(DAtim, exdat)
         CALL mjdate(exdat, jtime, dyfrac)
      END IF

      !       assemble the values to be written to a single record
      nc = 0
      IF (NPt > 0) THEN
         DO n = 1, NPt
            nc = nc + 1
            valnow = PAd(PTfp(n) + IVl1)
            CALL trans(CUvdat(9, nc), PIvltm, valnow, VAl(nc))
         END DO
      END IF

      IF (NMn > 0) THEN
         DO n = 1, NMn
            nc = nc + 1
            valnow = PAd(MNfp(n) + IVl1)
            CALL trans(CUvdat(9, nc), PIvltm, valnow, VAl(nc))
         END DO
      END IF

      IF (PIvlno == PIvltm) THEN
         !         time to write a line

         !         get date/time to external format
         CALL exdate(DAtim, exdat)

         pltnow = 0
         IF (PLtflg == 1) THEN
            !           check values against threshold
            DO n = 1, nc
               !               this value above threshold
               IF (VAl(n) > THresh) pltnow = 1
            END DO
         END IF

         IF (pltnow == 1) THEN
            !           write a line this interval
            IF (TYpefg == 1) THEN
               !             formatted pltgen file
               WRITE(PLotfl, 99010) COde, (exdat(n), n = 1, 5), (VAl(n), n = 1, nc)
            ELSE IF (TYpefg == 2 .OR. TYpefg == 4) THEN
               !             dtsf format
               exdat(6) = 0
               CALL timcvt(exdat)
               IF (TYpefg == 2) THEN
                  WRITE(PLotfl) jtime, dyfrac, (exdat(n), n = 1, 3), (VAl(n), n = 1, nc)
               ELSE
                  WRITE(PLotfl, REC=CUrrec) jtime, dyfrac, (exdat(n), n = 1, 3), (VAl(n), n = 1, nc)
                  !           write(99,*) "PLTGEN: REC=",CURREC," JTIME,DYFRAC,EXDAT,VALS"
                  !           write(99,*) JTIME,DYFRAC,(EXDAT(N),N=1,3),(VAL(N),N=1,NC)
                  CUrrec = CUrrec + 1
               END IF
            ELSE IF (TYpefg == 3) THEN
               !             ptsf format
               WRITE(PLotfl) jtime, VAl(1)
            END IF
         END IF

         !         reset val
         DO n = 1, nc
            trncod = CUvdat(9, n)
            !           caseentry trncod
            SELECT CASE (trncod)
            CASE (1)
            CASE (2)
            CASE (3)
               !           case 3 max
               VAl(n) = -1.0E30
               CYCLE
            CASE (4)
               !           case 4 min
               VAl(n) = 1.0E30
               CYCLE
            CASE (5)
            END SELECT
            !           case 1,2 and 5 sum,aver,last
            VAl(n) = 0.0
            !           endcase
            !         end loop
         END DO

         IF (PIvl <= 0) THEN
            !           determine how many intervals this month or year
            CALL pltagg(DAtim, NDay, PYrend, PIvl, idelt, PIvltm)
            PIvlno = 0
         END IF
      END IF

      !       update pipes for user-defined variable quantities
      CALL upquan(SPivl, SPopno)

   END DO

   IF (Lstcal == 1) THEN
      !       last interval of run
      IF (TYpefg == 2 .OR. TYpefg == 4) THEN
         !         feq dtsf file - write last record of all zeroes
         valnow = 0.0
         n = nc + 7
         CALL zipr(n, valnow, VAl)
         IF (TYpefg == 2) THEN
            WRITE(PLotfl)(VAl(n), n = 1, nc + 7)
         ELSE
            WRITE(PLotfl, REC=CUrrec)(VAl(n), n = 1, nc + 7)
         END IF
      ELSE IF (TYpefg == 3) THEN
         !         feq ptsf file - write last record of all zeroes
         valnow = 0.0
         WRITE(PLotfl) valnow, valnow, valnow
      END IF
   END IF
   99010 FORMAT(a4, 1X, i5, 4I3, 20(1PG14.7))

END SUBROUTINE pltgen
