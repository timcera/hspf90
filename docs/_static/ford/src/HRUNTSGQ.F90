SUBROUTINE chkseq(Olddat, Oldnum, Newnum, Oldoff, Datlen, Maxcrd, Begyr, File, Msgfl, Messu, Year, &
      Knt, Eflag, Newdat)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check validity of the date,newdat, and card number,
   !     newnum, of the new card and also make sure that the
   !     new card is in proper seuence. olddat and oldnum
   !     give the values for the old card. datlen gives
   !     the length of the date and maxcrd gives the
   !     maximum card number. the year field of newdat
   !     is adjusted so that it contains the calendar
   !     year and not just the last two digits of the
   !     calendar year.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT), DIMENSION(3) :: Olddat
   INTEGER, INTENT(OUT) :: Oldnum
   INTEGER, INTENT(IN) :: Newnum
   INTEGER, INTENT(OUT) :: Oldoff
   INTEGER, INTENT(IN) :: Datlen
   INTEGER, INTENT(IN) :: Maxcrd
   INTEGER, INTENT(IN) :: Begyr
   INTEGER, INTENT(IN) :: File
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Year
   INTEGER, INTENT(IN) :: Knt
   INTEGER, INTENT(OUT) :: Eflag
   INTEGER, INTENT(INOUT), DIMENSION(3) :: Newdat

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OLDDAT - ???
   !     OLDNUM - ???
   !     NEWNUM - ???
   !     OLDOFF - ???
   !     DATLEN - ???
   !     MAXCRD - ???
   !     BEGYR  - year at start of run
   !     FILE   - ???
   !     MSGFL  - fortran unit number of HSPF message file
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     YEAR   - current year of simulation
   !     KNT    - ???
   !     EFLAG  - ???
   !     NEWDAT - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER :: dy, err, i, maxdy, mn, newoff, sclu, sgrp, yr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: dypmon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstd, omsti, tdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 232
   !     expand the new date with valid values.
   i = Datlen + 1
   DO WHILE (i <= 3)
      Newdat(i) = 1
      i = i + 1
   END DO

   !     check date for validity.
   IF (Newdat(1) < 100) THEN
      !       two-digit year was input - use century of current sim date
      yr = Newdat(1) + 100 * (Year / 100)
      IF ((Newdat(1) == 0) .AND. (mod(Year, 100) == 99)) THEN
         !         assume next card has jumped the century boundary
         yr = yr + 100
      ELSE IF ((Newdat(1) >= 90) .AND. (mod(Year, 100) < 10)) THEN
         !         assume cards start at end of previous century
         yr = yr - 100
      END IF
      Newdat(1) = yr
   END IF

   mn = Newdat(2)
   dy = Newdat(3)
   err = 0
   Eflag = 0

   IF (yr < 0) err = 1
   IF (Datlen > 1) THEN
      !       check the month.
      IF (mn < 1 .OR. mn > 12) err = 1
      IF (err == 0 .AND. Datlen > 2) THEN
         !         check the day.
         maxdy = dypmon(yr, mn)
         IF (dy < 1 .OR. dy > maxdy) err = 1
      END IF
   END IF

   IF (err > 0) THEN
      Eflag = 1
      err = 0
      datim(1) = yr
      datim(2) = mn
      datim(3) = dy
      datim(4) = 1
      datim(5) = 1
      CALL omstd(datim)
      CALL omsti(File)
      CALL omsti(Newdat(1))
      CALL omsti(Newdat(2))
      CALL omsti(Newdat(3))
      sgrp = 15
      CALL omsg(Messu, Msgfl, sclu, sgrp, Knt)
   END IF

   !     check card number.
   IF (Newnum <= 0 .OR. Newnum > Maxcrd) THEN
      Eflag = 1
      datim(1) = yr
      datim(2) = mn
      datim(3) = dy
      datim(4) = 1
      datim(5) = 1
      CALL omstd(datim)
      CALL omsti(File)
      CALL omsti(Newnum)
      CALL omsti(Newdat(1))
      CALL omsti(Newdat(2))
      CALL omsti(Newdat(3))
      sgrp = 16
      CALL omsg(Messu, Msgfl, sclu, sgrp, Knt)
   END IF

   !     check sequence of the card if date is valid.
   IF (Eflag == 0 .AND. Begyr <= yr) THEN
      CALL tdif(Begyr, Newdat(1), Newdat(2), Newdat(3), newoff)

      IF (Oldnum < 0) THEN
         !         clear the sequence checking flag
         Oldnum = Newnum
      ELSE IF (newoff < Oldoff .OR. (newoff + Newnum) <= (Oldoff + Oldnum)) THEN
         Eflag = 1
         !           cards out of sequence.
         datim(1) = Olddat(1)
         datim(2) = Olddat(2)
         datim(3) = Olddat(3)
         datim(4) = 1
         datim(5) = 1
         CALL omstd(datim)
         CALL omsti(File)
         CALL omsti(Newnum)
         CALL omsti(Newdat(1))
         CALL omsti(Newdat(2))
         CALL omsti(Newdat(3))
         CALL omsti(Oldnum)
         CALL omsti(Olddat(1))
         CALL omsti(Olddat(2))
         CALL omsti(Olddat(3))
         sgrp = 17
         CALL omsg(Messu, Msgfl, sclu, sgrp, Knt)
      ELSE
         !           cards are in proper sequence.
         DO i = 1, 3
            Olddat(i) = Newdat(i)
         END DO
         Oldnum = Newnum
         Oldoff = newoff
      END IF
   END IF

END SUBROUTINE chkseq


!     4.1.2.1.2

SUBROUTINE dacrd(Endmin, Maxcnt, Min, Tloc)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         begyr, &
         inpstr, &
         endf, &
         year, &
         tyrend, &
         pvar, &
         testfg, &
         msgfl, &
         messu, &
         knt, &
         crdno, &
         crdseq, &
         oldoff, &
         crdval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read a card with a hydrocomp daily format and calculate the
   !     minute at start and end of card.  return the card values in
   !     array crdval and the number of values maxcnt

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Endmin
   INTEGER, INTENT(INOUT) :: Maxcnt
   INTEGER, INTENT(INOUT) :: Min
   REAL, INTENT(IN), DIMENSION(12) :: Tloc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ENDMIN - ???
   !     MAXCNT - ???
   !     MIN    - ???
   !     TLOC   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(3) :: crddat
   INTEGER :: crdnum, crdyr, datlen, dy, eflag, i, i4, lpyrf1, maxcrd, numval, sclu, sgrp
   INTEGER, DIMENSION(5) :: datim

   !  + + + EQUIVALENCES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chkseq, fdatim, lpyear, omsg, omstd, omsti, seqrd, tdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 232
   IF (TEstfg >= 1) WRITE(MEssu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING DACRD")

   !     Fmtcls= 2

   datlen = 2
   maxcrd = 3
   numval = 11

   !     Format in instruction file

   eflag = 0
   Loop_1_1: DO WHILE (ENdf/=1)

      !       read current line
      CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, crdnum, &
            crdval)
      IF (ENdf == 1) EXIT Loop_1_1

      !       check current line for validity
      CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, MEssu, YEar, &
            KNt, eflag, crddat)
      IF (eflag/=1) THEN

         !     Year is year at beginning of inpad
         !     Crdyr is year on card
         crdyr = crddat(1)

         !     Whiledo crdyr< year then
         Loop_2_3: DO WHILE (crdyr < YEar)
            eflag = 0
            Loop_3_2: DO WHILE (ENdf/=1)

               !         read current line
               CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, &
                     crdnum, crdval)
               IF (ENdf == 1) EXIT Loop_3_2

               !         check current line for validity
               CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, &
                     MEssu, YEar, KNt, eflag, crddat)
               IF (eflag/=1) THEN
                  crdyr = crddat(1)
                  CYCLE Loop_2_3
               END IF
            END DO Loop_3_2
            EXIT Loop_1_1
         END DO Loop_2_3
         !     Enddo

         !     Calculate first minute on card, min, relative to year of
         !     Start of run
         !     Tdif returns minute of start of day.  to get end of this day
         !     Interval, add 24 hours or ask for start of next day.
         IF (CRdno == 1) dy = 2
         IF (CRdno == 2) dy = 12
         IF (CRdno == 3) dy = 22
         CALL tdif(BEgyr, CRdseq(1), CRdseq(2), dy, Min)

         !     Calculate endmin on card
         IF (CRdno == 3) THEN

            !       crdno is 3

            !       case entry month
            i4 = CRdseq(2)
            SELECT CASE (i4)
            CASE (1)
               GOTO 20
            CASE (2)

               !       case feb.   2
               !         get leap year flag for crdyr
               CALL lpyear(crdyr, lpyrf1)
               IF (lpyrf1/=1) THEN

                  Endmin = Min + 7 * 1440
                  Maxcnt = 8
               ELSE
                  Endmin = Min + 8 * 1440
                  Maxcnt = 9
               END IF
               GOTO 100
            CASE (3)
               GOTO 20
            CASE (4)
            CASE (5)
               GOTO 20
            CASE (6)
            CASE (7)
               GOTO 20
            CASE (8)
               GOTO 20
            CASE (9)
            CASE (10)
               GOTO 20
            CASE (11)
            CASE (12)
               GOTO 20
            CASE (13)

               !       case error
               CALL fdatim(INpstr, YEar, TYrend, datim)
               CALL omstd(datim)
               CALL omsti(FIle)
               CALL omsti(FIle)
               CALL omsti(CRdseq(2))
               sgrp = 14
               CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)

               !       endcase

               GOTO 100
            END SELECT

            !       case apr., june, sept., nov.   4,6,9,11
            Endmin = Min + 9 * 1440
            !         maximum number of values allowed in crdval
            Maxcnt = 10
         ELSE
            !       crdno is 1 or 2
            Endmin = Min + 9 * 1440
            !       maximum number of values allowed in crdval
            Maxcnt = 10
         END IF
         GOTO 100

         !       case jan.,mar.,may,july,aug.,oct.,dec.    1,3,5,7,8,10,12
         20 Endmin = Min + 10 * 1440
         Maxcnt = 11
         GOTO 100
      END IF
   END DO Loop_1_1

   !     End of file.  set min, endmin, and card year to values
   !     Larger than ever used.
   Min = 60000000
   Endmin = 60000000
   CRdseq(1) = 3000
   ENdf = 1

   100 IF (TEstfg >= 2) WRITE(MEssu, 99002) Min, Endmin, Maxcnt, (crdval(i), i = 1, 11)
   99002 FORMAT(3X, "MIN=", i12, 3X, "ENDMIN=", i12, 3X, "MAXCNT=", i6, 3X, "CARD VALUES=", &
         3(e16.7, 3X), (/, 3X, 6(e16.7, 3X)))

END SUBROUTINE dacrd


!     4.1.2.1.6

SUBROUTINE fifcrd(Endmin, Maxcnt, Min, Tloc)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         begyr, &
         endf, &
         year, &
         pvar, &
         testfg, &
         msgfl, &
         messu, &
         knt, &
         crdno, &
         crdseq, &
         oldoff, &
         crdval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read a card with a hydrocomp 15-minute format and calculate the
   !     minute at start and end of card.  return the card values in
   !     array crdval and number of values, maxcnt.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Endmin
   INTEGER, INTENT(INOUT) :: Maxcnt
   INTEGER, INTENT(INOUT) :: Min
   REAL, INTENT(IN), DIMENSION(12) :: Tloc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ENDMIN - ???
   !     MAXCNT - ???
   !     MIN    - ???
   !     TLOC   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(3) :: crddat
   INTEGER :: crdnum, crdyr, datlen, eflag, i, maxcrd, numval, sclu

   !  + + + EQUIVALENCES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chkseq, seqrd, tdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (TEstfg >= 1) WRITE(MEssu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING FIFCRD")

   !     Fmtcls= 6

   sclu = 232
   datlen = 3
   maxcrd = 8
   numval = 12

   !     Format is in instruction file

   eflag = 0
   Loop_1_1: DO WHILE (ENdf/=1)

      !       read current line
      CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, crdnum, &
            crdval)
      IF (ENdf == 1) EXIT Loop_1_1

      !       check current line for validity
      CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, MEssu, YEar, &
            KNt, eflag, crddat)
      IF (eflag/=1) THEN

         !     Year is year at beginning of inpad
         !     Crdyr is year on card
         crdyr = crddat(1)
         !     Whiledo crdyr< year
         Loop_2_3: DO WHILE (crdyr < YEar)
            eflag = 0
            Loop_3_2: DO WHILE (ENdf/=1)

               !         read current line
               CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, &
                     crdnum, crdval)
               IF (ENdf == 1) EXIT Loop_3_2

               !         check current line for validity
               CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, &
                     MEssu, YEar, KNt, eflag, crddat)
               IF (eflag/=1) THEN
                  crdyr = crddat(1)
                  CYCLE Loop_2_3
               END IF
            END DO Loop_3_2
            EXIT Loop_1_1
         END DO Loop_2_3
         !     Endo

         !     Calculate first minute on card, min, relative to year at start
         !     Of run
         CALL tdif(BEgyr, CRdseq(1), CRdseq(2), CRdseq(3), Min)
         Min = Min + (CRdno - 1) * 180 + 15

         !     Calculate endmin on card
         Endmin = Min + 165

         !     Maximum number of values allowed in crdval
         Maxcnt = 12

         GOTO 100
      END IF
   END DO Loop_1_1

   !     End of file.  set min, endmin, and card year to values
   !     Larger than ever used
   Min = 60000000
   Endmin = 60000000
   CRdseq(1) = 3000
   ENdf = 1

   100 IF (TEstfg >= 2) WRITE(MEssu, 99002) Min, Endmin, Maxcnt, (crdval(i), i = 1, 12)
   99002 FORMAT(3X, "MIN=", i12, 3X, "ENDMIN=", i12, 3X, "MAXCNT=", i6, 3X, "CARDVALUES=", &
         3(e16.7, 3X), (/, 3X, 6(e16.7, 3X)))

END SUBROUTINE fifcrd


!     4.1.2.1.5

SUBROUTINE fivcrd(Endmin, Maxcnt, Min, Tloc)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         begyr, &
         endf, &
         year, &
         pvar, &
         testfg, &
         msgfl, &
         messu, &
         knt, &
         crdno, &
         crdseq, &
         oldoff, &
         crdval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read a card with a hydrocomp 15-minute format and calculate the
   !     minute at start and end of card.  return the card values in
   !     array crdval and number of values, maxcnt.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Endmin
   INTEGER, INTENT(INOUT) :: Maxcnt
   INTEGER, INTENT(INOUT) :: Min
   REAL, INTENT(IN), DIMENSION(12) :: Tloc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ENDMIN - ???
   !     MAXCNT - ???
   !     MIN    - ???
   !     TLOC   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(3) :: crddat
   INTEGER :: crdnum, crdyr, datlen, eflag, i, maxcrd, numval, sclu

   !  + + + EQUIVALENCES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chkseq, seqrd, tdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (TEstfg >= 1) WRITE(MEssu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING FIVCRD")

   !     Fmtcls= 5

   sclu = 232
   datlen = 3
   maxcrd = 8
   numval = 36

   !     Format is in instruction file

   eflag = 0
   Loop_1_1: DO WHILE (ENdf/=1)

      !       read current line
      CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, crdnum, &
            crdval)
      IF (ENdf == 1) EXIT Loop_1_1

      !       check current line for validity
      CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, MEssu, YEar, &
            KNt, eflag, crddat)
      IF (eflag/=1) THEN

         !     Year is year at beginning of inpad
         !     Crdyr is year on card
         crdyr = crddat(1)
         !     Whiledo crdyr< year
         Loop_2_3: DO WHILE (crdyr < YEar)
            eflag = 0
            Loop_3_2: DO WHILE (ENdf/=1)

               !         read current line
               CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, &
                     crdnum, crdval)
               IF (ENdf == 1) EXIT Loop_3_2

               !         check current line for validity
               CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, &
                     MEssu, YEar, KNt, eflag, crddat)
               IF (eflag/=1) THEN
                  crdyr = crddat(1)
                  CYCLE Loop_2_3
               END IF
            END DO Loop_3_2
            EXIT Loop_1_1
         END DO Loop_2_3
         !     Endo

         !     Calculate first minute on card, min, relative to year at start
         !     Of run
         CALL tdif(BEgyr, CRdseq(1), CRdseq(2), CRdseq(3), Min)
         Min = Min + (CRdno - 1) * 180 + 5

         !     Calculate endmin on card
         Endmin = Min + 175

         !     Maximum number of values allowed in crdval
         Maxcnt = 36

         GOTO 100
      END IF
   END DO Loop_1_1

   !     End of file.  set min, endmin, and card year to values
   !     Larger than ever used
   Min = 60000000
   Endmin = 60000000
   CRdseq(1) = 3000
   ENdf = 1

   100 IF (TEstfg >= 2) WRITE(MEssu, 99002) Min, Endmin, Maxcnt, (crdval(i), i = 1, 36)
   99002 FORMAT(3X, "MIN=", i12, 3X, "ENDMIN=", i12, 3X, "MAXCNT=", i6, 3X, "CARDVALUES=", &
         3(e16.7, 3X), (/, 3X, 6(e16.7, 3X)))

END SUBROUTINE fivcrd


!     4.1.2

SUBROUTINE getseq(Delt, Width)
   USE hspf_tss_scratch_state, ONLY: file, &
         deltat, &
         fmtcls, &
         inpstr, &
         year, &
         tyrend, &
         testfg, &
         msgfl, &
         messu, &
         knt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get values from a sequential file and fill a row of the inpad

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Width

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - simulation time interval in minutes
   !     WIDTH  - inpad width

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(5) :: datim
   INTEGER :: inpend, inptim, sclu, sgrp, wordi

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dacrd, fdatim, fifcrd, fivcrd, hrcrd, mocrd, omsg, omstd, omsti, seqinp, smocrd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 232
   IF (TEstfg >= 1) THEN
      WRITE(MEssu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ENTERING GETSEQ")
   END IF
   IF (TEstfg >= 2) THEN
      WRITE(MEssu, 99002) Delt, Width, INpstr, FMtcls
      99002 FORMAT(3X, "INPAD DELT AND WIDTH=", i6, i12, 3X, "INPSTR=", i12, 3X, &
            "FORMAT CLASS=", i6)
   END IF

   !     Agg/disagg is not allowed
   !     Check delt and delta are equal if not monthly or semi-monthly data
   IF (FMtcls/=3 .AND. FMtcls/=4) THEN
      IF (Delt/=DEltat) THEN
         CALL fdatim(INpstr, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsti(Delt)
         CALL omsti(DEltat)
         CALL omsti(FIle)
         sgrp = 10
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF
   END IF

   inptim = INpstr

   !     Calculate end time of inpad
   wordi = Width
   inpend = (wordi - 1) * Delt + INpstr

   !     Case entry fmtcls
   SELECT CASE (FMtcls)
   CASE (1)
   CASE (2)

      !     Case hydrocomp daily mean data
      !       increment inptim to point to first interval
      inptim = inptim + Delt
      CALL seqinp(Delt, inpend, dacrd, inptim)
      RETURN
   CASE (3)

      !     Case hydrocomp semi-monthly mean data
      IF (Delt/=1440) THEN
         !         time interval on inpad is not daily
         CALL fdatim(INpstr, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsti(Delt)
         CALL omsti(DEltat)
         CALL omsti(FIle)
         CALL omsti(FMtcls)
         sgrp = 11
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF

      !       increment inptim to point to first interval
      inptim = inptim + Delt
      CALL seqinp(Delt, inpend, smocrd, inptim)
      RETURN
   CASE (4)

      !     Case hydrocomp monthly mean data
      IF (Delt/=1440) THEN
         !         time interval on inpad is not daily
         CALL fdatim(INpstr, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsti(Delt)
         CALL omsti(DEltat)
         CALL omsti(FIle)
         CALL omsti(FMtcls)
         sgrp = 11
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF

      !       increment inptim to point to first interval
      inptim = inptim + Delt
      CALL seqinp(Delt, inpend, mocrd, inptim)
      RETURN
   CASE (5)

      !     Case hydrocomp 5-minute mean data
      !       increment inptim to point to first interval
      inptim = inptim + Delt
      CALL seqinp(Delt, inpend, fivcrd, inptim)
      RETURN
   CASE (6)

      !     Case hydrocomp 15-minute mean data
      !       increment inptim to point to first interval
      inptim = inptim + Delt
      CALL seqinp(Delt, inpend, fifcrd, inptim)
      RETURN
   CASE (7)

      !     Case error
      CALL fdatim(INpstr, YEar, TYrend, datim)
      CALL omstd(datim)
      CALL omsti(FIle)
      CALL omsti(FMtcls)
      CALL omsti(FIle)
      sgrp = 12
      CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      RETURN
   END SELECT

   !     Case hydrocomp hourly mean data
   !       increment inptim to point to first interval
   inptim = inptim + Delt
   CALL seqinp(Delt, inpend, hrcrd, inptim)

   !     Endcase

END SUBROUTINE getseq


!     4.1.2.1.1

SUBROUTINE hrcrd(Endmin, Maxcnt, Min, Tloc)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         begyr, &
         endf, &
         year, &
         pvar, &
         testfg, &
         msgfl, &
         messu, &
         knt, &
         crdno, &
         crdseq, &
         oldoff, &
         crdval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read a card with a hydrocomp hourly format and calculate the
   !     minute at start and end of card.  return the card values in
   !     array crdval and number of values, maxcnt.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Endmin
   INTEGER, INTENT(INOUT) :: Maxcnt
   INTEGER, INTENT(INOUT) :: Min
   REAL, INTENT(IN), DIMENSION(12) :: Tloc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ENDMIN - ???
   !     MAXCNT - ???
   !     MIN    - ???
   !     TLOC   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(3) :: crddat
   INTEGER :: crdnum, crdyr, datlen, eflag, i, maxcrd, numval, sclu

   !  + + + EQUIVALENCES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chkseq, seqrd, tdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (TEstfg >= 1) WRITE(MEssu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING HRCRD")

   !     Fmtcls= 1

   sclu = 232
   datlen = 3
   maxcrd = 2
   numval = 12

   !     Format is in instruction file

   eflag = 0
   Loop_1_1: DO WHILE (ENdf/=1)

      !       read current line
      CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, crdnum, &
            crdval)
      IF (ENdf == 1) EXIT Loop_1_1

      !       check current line for validity
      CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, MEssu, YEar, &
            KNt, eflag, crddat)
      IF (eflag/=1) THEN

         !     Year is year at beginning of inpad
         !     Crdyr is year on card
         crdyr = crddat(1)
         !     Whiledo crdyr< year
         Loop_2_3: DO WHILE (crdyr < YEar)
            eflag = 0
            Loop_3_2: DO WHILE (ENdf/=1)

               !         read current line
               CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, &
                     crdnum, crdval)
               IF (ENdf == 1) EXIT Loop_3_2

               !         check current line for validity
               CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, &
                     MEssu, YEar, KNt, eflag, crddat)
               IF (eflag/=1) THEN
                  crdyr = crddat(1)
                  CYCLE Loop_2_3
               END IF
            END DO Loop_3_2
            EXIT Loop_1_1
         END DO Loop_2_3
         !     Endo

         !     Calculate first minute on card, min, relative to year at start
         !     Of run
         CALL tdif(BEgyr, CRdseq(1), CRdseq(2), CRdseq(3), Min)
         IF (CRdno/=1) THEN
            Min = Min + 780
         ELSE
            Min = Min + 60
         END IF

         !     Calculate endmin on card
         Endmin = Min + 660

         !     Maximum number of values allowed in crdval
         Maxcnt = 12

         GOTO 100
      END IF
   END DO Loop_1_1

   !     End of file.  set min, endmin, and card year to values
   !     Larger than ever used
   Min = 60000000
   Endmin = 60000000
   CRdseq(1) = 3000
   ENdf = 1

   100 IF (TEstfg >= 2) WRITE(MEssu, 99002) Min, Endmin, Maxcnt, (crdval(i), i = 1, 12)
   99002 FORMAT(3X, "MIN=", i12, 3X, "ENDMIN=", i12, 3X, "MAXCNT=", i6, 3X, "CARDVALUES=", &
         3(e16.7, 3X), (/3X, 6(e16.7, 3X)))

END SUBROUTINE hrcrd


!     4.1.2.1.4

SUBROUTINE mocrd(Endmin, Maxcnt, Min, Tloc)
   USE hspf_tss_scratch_state, ONLY: file, &
         begyr, &
         endf, &
         year, &
         mo, &
         pvar, &
         testfg, &
         msgfl, &
         messu, &
         knt, &
         crdno, &
         crdseq, &
         oldoff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read a card with hydrocomp monthly format and calculate the
   !     minute at start and end of card.  return the card values in
   !     array crdval and number of values, maxcnt.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Endmin
   INTEGER, INTENT(INOUT) :: Maxcnt
   INTEGER, INTENT(INOUT) :: Min
   REAL, INTENT(INOUT), DIMENSION(12) :: Tloc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ENDMIN - ???
   !     MAXCNT - ???
   !     MIN    - ???
   !     TLOC   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(3) :: crddat
   INTEGER :: crdnum, crdyr, datlen, dy, eflag, i, lpyrf1, maxcrd, numval, sclu

   !  + + + EQUIVALENCES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chkseq, lpyear, moval, seqrd, tdif

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(80A1)

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (TEstfg >= 1) WRITE(MEssu, 99002)

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(/, " ENTERING MOCRD")

   !     Fmtcls= 4

   sclu = 232
   datlen = 1
   maxcrd = 1
   numval = 12

   !     Crdnum set to 1 because crdnum not read
   crdnum = 1
   !     Format in instruction file

   !     Place the new card values in a temporary location, tloc
   eflag = 0
   Loop_1_1: DO WHILE (ENdf/=1)

      !       read current line
      CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, crdnum, Tloc)
      IF (ENdf == 1) EXIT Loop_1_1

      !       check current line for validity
      CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, MEssu, YEar, &
            KNt, eflag, crddat)
      IF (eflag/=1) THEN

         !     Year is year at beginning of inpad
         !     Crdyr is year on card
         crdyr = crddat(1)

         !     Whiledo crdyr< year then
         Loop_2_3: DO WHILE (crdyr < YEar)
            eflag = 0
            Loop_3_2: DO WHILE (ENdf/=1)

               !         read current line
               CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, &
                     crdnum, Tloc)
               IF (ENdf == 1) EXIT Loop_3_2

               !         check current line for validity
               CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, &
                     MEssu, YEar, KNt, eflag, crddat)
               IF (eflag/=1) THEN
                  crdyr = crddat(1)
                  CYCLE Loop_2_3
               END IF
            END DO Loop_3_2
            EXIT Loop_1_1
         END DO Loop_2_3
         !     Enddo

         !     Calculate first minute on card, min, relative to year of
         !     Start of run

         MO = 1
         dy = 2
         CALL tdif(BEgyr, CRdseq(1), MO, dy, Min)

         !       calculate endmin on card
         !       set leap year flag for year on card
         CALL lpyear(crdyr, lpyrf1)

         IF (lpyrf1/=1) THEN

            !         524160 = 364*1440
            Endmin = Min + 524160

            Maxcnt = 365

            !         place daily values in crdval

            CALL moval(lpyrf1, Tloc)
         ELSE
            !         525600 = 365*1440
            Endmin = Min + 525600

            !         maximum number of values allowed in crdval
            !         each month is expanded to daily values
            Maxcnt = 366

            !         place daily values in crdval
            CALL moval(lpyrf1, Tloc)
         END IF
         GOTO 100
      END IF
   END DO Loop_1_1

   !     End of file
   !     Set min,endmin, and crdyr to larger than ever used
   Min = 60000000
   Endmin = 60000000
   crdyr = 3000
   ENdf = 1

   100 IF (TEstfg >= 2) WRITE(MEssu, 99003) Min, Endmin, Maxcnt, (Tloc(i), i = 1, 12)
   99003 FORMAT(3X, "MIN=", i12, 3X, "ENDMIN=", i12, 3X, "MAXCNT=", i6, 3X, "MONTH CRD VALS", &
         3(e16.7, 3X), (/, 3X, 6(e16.7, 3X)))

END SUBROUTINE mocrd


!     4.1.2.1.4.1

SUBROUTINE moval(Lpyrf1, Tloc)
   USE hspf_tss_scratch_state, ONLY: testfg, &
         messu, &
         crdval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Place monthly data values in crdval(*) after disaggregating
   !     into daily values

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lpyrf1
   REAL, INTENT(IN), DIMENSION(12) :: Tloc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LPYRF1 - ???
   !     TLOC   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, pt

   !  + + + EQUIVALENCES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (TEstfg >= 1) WRITE(MEssu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING MOVAL")

   !     Pt points to location in array crdval for disaggregated value
   pt = 0

   DO i = 1, 12

      !     Case entry month
      SELECT CASE (i)
      CASE (1)
      CASE (2)

         !       case 2
         !         feb. has 28 or 29 days
         IF (Lpyrf1/=1) THEN

            DO j = 1, 28
               pt = pt + 1
               crdval(pt) = Tloc(i)

            END DO
         ELSE
            DO j = 1, 29
               pt = pt + 1
               crdval(pt) = Tloc(i)
            END DO
         END IF
         CYCLE
      CASE (3)
      CASE (4)
         GOTO 50
      CASE (5)
      CASE (6)
         GOTO 50
      CASE (7)
      CASE (8)
      CASE (9)
         GOTO 50
      CASE (10)
      CASE (11)
         GOTO 50
      CASE (12)
      END SELECT

      !       case 1,3,5,7,8,10,12
      !         jan.,mar.,may,july,aug.,oct.,dec. have 31 days
      DO j = 1, 31
         pt = pt + 1
         crdval(pt) = Tloc(i)
      END DO
      CYCLE

      !       case 4,6,9,11
      !         apr.,june,sept.,nov. have 30 days
      50 DO j = 1, 30
         pt = pt + 1
         crdval(pt) = Tloc(i)

      END DO

      !       case error
      !       endcase

   END DO

END SUBROUTINE moval


!     4.1.2.1

SUBROUTINE seqinp(Delt, Inpend, subnam, Inptim)
   USE hspf_tss_scratch_state, ONLY: &
         file, &
         deltat, &
         fmtcls, &
         tendr, &
         gapval, &
         ltrnfg, &
         inpstr, &
         year, &
         lpyrfg, &
         tyrend, &
         stkind, &
         a, &
         b, &
         xvar, &
         suitfg, &
         testfg, &
         undef, &
         msgfl, &
         messu, &
         knt, &
         crdno, &
         crdval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read a sequential file using proper format,
   !     and fill an inpad row

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Inpend
   INTEGER, INTENT(INOUT) :: Inptim

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - simulation time interval in minutes
   !     INPEND - ???
   !     SUBNAM - ???
   !     INPTIM - points to the end of the interval containing the mean
   !              value being transferred.

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: crdcnt, endmin, i1, maxcnt, min, npts, sclu, sgrp
   INTEGER, DIMENSION(5) :: datim
   REAL, DIMENSION(12) :: tloc

   !  + + + EQUIVALENCES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL subnam
   EXTERNAL fdatim, inmod, lpyear, ltran, omsg, omstd, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 232
   i1 = 1
   IF (TEstfg >= 1) WRITE(MEssu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING SEQINP")
   IF (TEstfg >= 2) WRITE(MEssu, 99002) FMtcls, Inpend
   99002 FORMAT(3X, "FMTCLS=", i6, 3X, "INPEND=", i12)

   !     Npts is the offset from vopadr at which values
   !     are placed in the inpad.  npts=1 for mean
   !     value data and npts=0 for point value data.
   !     mean value data is currently supported.

   npts = 1

   !     Call subroutine that reads a card or record with the proper
   !     Format and returns min, endmin, crdval(*), and maxcnt.
   CALL subnam(endmin, maxcnt, min, tloc)

   !     Crdcnt points to a data value in crdval
   crdcnt = 1

   !     Do until inptim> inpend or inptim > tendr
   100 IF (min > endmin) THEN
      !         read next card and return min, endmin, crdval(*) and maxcnt
      CALL subnam(endmin, maxcnt, min, tloc)

      crdcnt = 1
   END IF

   IF (min < Inptim) THEN
      !         check if time needed is on this card
      !         whiledo endmin< inptim
      DO WHILE (endmin < Inptim)
         !           read next card and return min, endmin, crdval(*) and maxcnt
         CALL subnam(endmin, maxcnt, min, tloc)

         crdcnt = 1
      END DO
      !         enddo

      !         check if present card has inptim
      IF ((min <= Inptim) .AND. (Inptim <= endmin)) THEN
         !            get value and time on card that is at inptim
         crdcnt = (Inptim - min) / DEltat + 1
         min = Inptim
      END IF
   END IF

   IF (min <= Inptim) THEN

      !         min= inptim
      !         check that crdcnt never exceeds allowable size for number
      !         of values read in this format
      IF (crdcnt > maxcnt) THEN
         CALL fdatim(Inptim, YEar, TYrend, datim)
         CALL omstd(datim)
         CALL omsti(FIle)
         CALL omsti(maxcnt)
         CALL omsti(crdcnt)
         CALL omsti(FIle)
         sgrp = 13
         CALL omsg(MEssu, MSgfl, sclu, sgrp, KNt)
      END IF

      XVar(1) = crdval(crdcnt)
      !         perform linear transformation
      IF (LTrnfg == 1) CALL ltran(i1, A, B, XVar)

      npts = npts + 1
      !         insert on inpad
      CALL inmod(npts)

      Inptim = Inptim + Delt

      !         check for crossing year end boundary
      IF (Inptim > TYrend) THEN
         YEar = YEar + 1
         !           set lpyrfg for this new year
         CALL lpyear(YEar, LPyrfg)
         IF (LPyrfg == 0) THEN
            TYrend = 525600 + TYrend
         ELSE
            TYrend = 527040 + TYrend
         END IF
      END IF

      crdcnt = crdcnt + 1
      min = min + DEltat
   ELSE
      !         fill gaps with zero or undefined values
      IF (GApval > UNdef) THEN
         !           set suitfg off except for first mean value
         IF (STkind(1)/=1) THEN
            !             mean data on inpad
            IF (INpstr/=Inptim) SUitfg = 0
         ELSE
            SUitfg = 0
         END IF
      END IF
      Loop_1_1: DO

         !         do until inptim> or = min or inptim> inpend or inptim> tendr
         !           place gapval on inpad at inptim
         XVar(1) = GApval
         npts = npts + 1
         CALL inmod(npts)
         Inptim = Inptim + Delt

         !           check for crossing year end boundary
         IF (Inptim > TYrend) THEN
            YEar = YEar + 1
            !             set lpyrfg for this new year
            CALL lpyear(YEar, LPyrfg)
            IF (LPyrfg == 0) THEN
               TYrend = 525600 + TYrend
            ELSE
               TYrend = 527040 + TYrend
            END IF
         END IF

         !         enddo
         IF (Inptim >= min .OR. Inptim > Inpend .OR. Inptim > TEndr) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   IF (TEstfg >= 2) WRITE(MEssu, 99003) crdcnt, npts, Inptim, XVar(1)
   99003 FORMAT(3X, "CRDCNT=", i6, 3X, "NPTS=", i6, 3X, "INPTIM=", i12, 3X, &
         "VALUE PLACED ON INPAD=", e16.7)

   IF (Inptim <= Inpend .AND. Inptim <= TEndr) GOTO 100

   !     Enddo

   !     If all values on present card not used, backspace to reread
   !     This card
   IF (endmin >= Inpend) THEN
      BACKSPACE FIle
      !       reset checking for sequential input
      CRdno = -1
   END IF

END SUBROUTINE seqinp


!     4.1.2.1.3

SUBROUTINE smocrd(Endmin, Maxcnt, Min, Tloc)
   USE hspf_tss_scratch_state, ONLY: file, &
         begyr, &
         endf, &
         year, &
         mo, &
         pvar, &
         testfg, &
         msgfl, &
         messu, &
         knt, &
         crdno, &
         crdseq, &
         oldoff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read a card with hydrocomp semi-monthly format and calculate the
   !     mnute at start and end of card.  return the card values in
   !     array crdval and number of values, maxcnt.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Endmin
   INTEGER, INTENT(INOUT) :: Maxcnt
   INTEGER, INTENT(INOUT) :: Min
   REAL, INTENT(INOUT), DIMENSION(12) :: Tloc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ENDMIN - ???
   !     MAXCNT - ???
   !     MIN    - ???
   !     TLOC   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(3) :: crddat
   INTEGER :: crdnum, crdyr, datlen, dy, eflag, i, lpyrf1, maxcrd, numval, sclu

   !  + + + EQUIVALENCES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chkseq, lpyear, seqrd, smoval, tdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (TEstfg >= 1) WRITE(MEssu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING SMOCRD")

   !     Fmtcls= 3

   sclu = 232
   datlen = 1
   maxcrd = 2
   numval = 12

   !     Format in instruction file

   !     Place the new card values in a temporary location, tloc
   eflag = 0
   Loop_1_1: DO WHILE (ENdf/=1)

      !       read current line
      CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, crdnum, Tloc)
      IF (ENdf == 1) EXIT Loop_1_1

      !       check current line for validity
      CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, MEssu, YEar, &
            KNt, eflag, crddat)
      IF (eflag/=1) THEN

         !     Year is year at beginning of inpad
         !     Crdyr is year on card
         crdyr = crddat(1)

         !     Whiledo crdyr< year then
         Loop_2_3: DO WHILE (crdyr < YEar)
            eflag = 0
            Loop_3_2: DO WHILE (ENdf/=1)

               !         read current line
               CALL seqrd(PVar, FIle, datlen, numval, sclu, MEssu, MSgfl, KNt, ENdf, crddat, &
                     crdnum, Tloc)
               IF (ENdf == 1) EXIT Loop_3_2

               !         check current line for validity
               CALL chkseq(CRdseq, CRdno, crdnum, OLdoff, datlen, maxcrd, BEgyr, FIle, MSgfl, &
                     MEssu, YEar, KNt, eflag, crddat)
               IF (eflag/=1) THEN
                  crdyr = crddat(1)
                  CYCLE Loop_2_3
               END IF
            END DO Loop_3_2
            EXIT Loop_1_1
         END DO Loop_2_3
         !     Enddo

         !     Calculate first minute on card, min, relative to year of
         !     Start of run

         !       get leap year flag for crdyr
         CALL lpyear(crdyr, lpyrf1)
         !       min for semi-monthly is returned as minute at end
         !       of first day of the month
         IF (CRdno/=1) THEN
            MO = 7
            dy = 2
         ELSE
            dy = 2
            MO = 1
         END IF

         CALL tdif(BEgyr, CRdseq(1), MO, dy, Min)

         !       calculate endmin on card
         IF (CRdno/=1) THEN

            !         crdno  = 2, last half of year
            !         184 days in last half of year
            !         263520 = 183*1440
            Endmin = Min + 263520

            Maxcnt = 184

            !         place daily values in crdval

            CALL smoval(lpyrf1, Tloc)
            !         first half of year
         ELSE IF (lpyrf1/=1) THEN

            !           181 days in first half of year
            !           259200 = 180*1440
            Endmin = Min + 259200
            Maxcnt = 181

            !           place daily values in crdval

            CALL smoval(lpyrf1, Tloc)
         ELSE
            !           182 days in first half of year
            !           260640 = 181*1440
            Endmin = Min + 260640

            !           maximum number of values allowed in crdval
            !           each semi-month is expanded to daily values
            Maxcnt = 182

            !           place daily values in crdval
            CALL smoval(lpyrf1, Tloc)
         END IF
         GOTO 100
      END IF
   END DO Loop_1_1

   !     End of file
   !     Set min,endmin, and crdyr to larger than ever used
   Min = 60000000
   Endmin = 60000000
   crdyr = 3000
   ENdf = 1

   100 IF (TEstfg >= 2) WRITE(MEssu, 99002) Min, Endmin, Maxcnt, (Tloc(i), i = 1, 12)
   99002 FORMAT(3X, "MIN=", i12, 3X, "ENDMIN=", i12, 3X, "MAXCNT=", i6, 3X, "SEM-MON CRD VALS", &
         3(e16.7, 3X), (/, 3X, 6(e16.7, 3X)))

END SUBROUTINE smocrd


!     4.1.2.1.3.1

SUBROUTINE smoval(Lpyrf1, Tloc)
   USE hspf_tss_scratch_state, ONLY: testfg, &
         messu, &
         crdno, &
         crdval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Place semi-monthly data values in crdval(*) after
   !     disaggregating into daily values

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lpyrf1
   REAL, INTENT(IN), DIMENSION(12) :: Tloc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LPYRF1 - ???
   !     TLOC   - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION GETCOM + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, pt

   !  + + + EQUIVALENCES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (TEstfg >= 1) WRITE(MEssu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " ENTERING SMOVAL")

   !     Pt points to location in array crdval for disaggregated value
   pt = 0

   !     There are 6 months to an input card
   DO i = 1, 6
      !       disaggregate first half of each month
      DO j = 1, 15
         pt = pt + 1
         crdval(pt) = Tloc(i * 2 - 1)
      END DO

      IF (CRdno/=1) THEN

         CRdno = 2
         !         card read was for last half of year
         !         case entry i (last 6 months)
         SELECT CASE (i)
         CASE (1)
         CASE (2)
         CASE (3)
            GOTO 100
         CASE (4)
         CASE (5)
            GOTO 100
         CASE (6)
         END SELECT

         !         case 1,2,4,6
         !           july, aug.,oct.,dec. have 31 days
         DO j = 1, 16
            pt = pt + 1
            crdval(pt) = Tloc(i * 2)
         END DO
      ELSE
         !         card read was for first half of year

         !         case entry i (first 6 months)
         SELECT CASE (i)
         CASE (1)
         CASE (2)

            !         case 2
            !           feb.
            IF (Lpyrf1/=1) THEN
               DO j = 1, 13
                  pt = pt + 1
                  crdval(pt) = Tloc(4)

               END DO
            ELSE
               DO j = 1, 14
                  pt = pt + 1
                  crdval(pt) = Tloc(4)
               END DO
            END IF
            CYCLE
         CASE (3)
         CASE (4)
            GOTO 50
         CASE (5)
         CASE (6)
            GOTO 50
         END SELECT

         !         case 1,3,5
         !           jan., march, and may have 31 days
         DO j = 1, 16
            pt = pt + 1
            crdval(pt) = Tloc(i * 2)
         END DO
      END IF
      CYCLE

      !         case 4,6
      !           april and june have 30 days
      50 DO j = 1, 15
         pt = pt + 1
         crdval(pt) = Tloc(i * 2)
      END DO

      !         case error
      !         endcase

      CYCLE

      !         case 3,5
      !           sept. and nov. have 30 days
      100 DO j = 1, 15
         pt = pt + 1
         crdval(pt) = Tloc(i * 2)
      END DO

      !         case error
      !         endcase

      !     Enddo
   END DO

END SUBROUTINE smoval


SUBROUTINE seqrd(Pvar, File, Datlen, Numval, Sclu, Messu, Msgfl, Knt, Endf, Crddat, Crdnum, &
      Crdval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read a line from a sequential timeseries file and check for
   !     four-year dates.  If the existing format uses 'I2' as the year
   !     field format, and there are at least 2 blanks - i.e. '2X' or more -
   !     then the number of spaces is reduced by 2 and the year width is
   !     set to 4.  If a valid year can be read from the new field, then
   !     the year is updated.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN), DIMENSION(20) :: Pvar
   INTEGER, INTENT(IN) :: File
   INTEGER, INTENT(IN) :: Datlen
   INTEGER, INTENT(IN) :: Numval
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Knt
   INTEGER, INTENT(OUT) :: Endf
   INTEGER, INTENT(INOUT), DIMENSION(Datlen) :: Crddat
   INTEGER, INTENT(OUT) :: Crdnum
   REAL, INTENT(OUT), DIMENSION(Numval) :: Crdval

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(80) :: buff, pbuff
   CHARACTER(1), DIMENSION(80) :: buff1, pbuff1, pvarc1
   INTEGER :: epos, i, i1, ipos, numspc, sgrp, xpos, yr4, yrlen
   CHARACTER(4), DIMENSION(20) :: pvarc

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(pvarc1, pvarc), (buff1, buff), (pbuff1, pbuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrint, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrdel, copyc, omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   !     transfer format statement to local string
   DO i = 1, 20
      WRITE(pvarc(i), "(A4)") Pvar(i)
   END DO

   !     fetch line into memory
   READ(File, 99001, END=300) buff1

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(80A1)

   !     try to read with unmodified format
   READ(buff, pvarc, ERR=100)(Crddat(i), i = 1, Datlen), Crdnum, (Crdval(i), i = 1, Numval)
   GOTO 200
   !       error - cannot read card
   100 CALL omsti(File)
   i = 80
   CALL omstc(i, buff1)
   CALL omstc(i, pvarc1)
   sgrp = 21
   CALL omsg(Messu, Msgfl, Sclu, sgrp, Knt)

   200 IF (Crddat(1) < 100) THEN
      !       two-digit year was read - see if four digits are possible

      !       find beginning of year in format, which is the first integer
      i = 80
      ipos = strfnd(i, pvarc1, i1, "I")

      !       find comma which delimits the field width for the year
      i = 80 - ipos + 1
      epos = strfnd(i, pvarc1(ipos), i1, ",")

      !       see how wide year field is
      i = epos - ipos - 1
      IF (i == 1) THEN
         !         only a one digit field width is worth checking
         yrlen = chrint(i, pvarc1(ipos + 1))
      ELSE
         !         disallow century search
         yrlen = 999
      END IF
      IF (yrlen == 2) THEN
         !         unmodified format used two digits for the year

         !         check for first blank space in format, if any
         i = 80
         xpos = strfnd(i, pvarc1, i1, "X")
         IF ((xpos < 1) .OR. xpos > 4) xpos = 999

         IF (ipos > xpos) THEN
            !           there is blank space before year

            !           skip opening paren and get number of blanks
            i = xpos - 2
            numspc = chrint(i, pvarc1(2))
            IF (numspc >= 2) THEN
               !             there is room for a four-digit year

               !             copy beginning of format to local buffer
               CALL copyc(epos, pvarc1, pbuff1)
               !             force close of format
               pbuff1(epos) = ")"

               !             replace length of year field
               pbuff1(ipos + 1) = "4"

               !             replace length of blank space
               numspc = numspc - 2
               IF (numspc >= 10) THEN
                  !               stays two-digit x
                  WRITE(pbuff(xpos - 2:xpos - 1), "(I2)") numspc
               ELSE IF (numspc >= 8) THEN
                  !               was two-digit x and now is one-digit
                  WRITE(pbuff(xpos - 1:xpos - 1), "(I1)") numspc
                  !               delete leading digit after opening paren
                  i = 2
                  CALL chrdel(epos, i, pbuff1)
                  epos = epos - 1
                  ipos = ipos - 1
                  xpos = xpos - 1
               ELSE IF (numspc >= 1) THEN
                  !               stays one-digit x
                  WRITE(pbuff(xpos - 1:xpos - 1), "(I1)") numspc
               ELSE IF (numspc == 0) THEN
                  !               was two spaces, now is zero, so delete '2X,'
                  i = 2
                  CALL chrdel(i, epos, pbuff1)
                  CALL chrdel(i, epos, pbuff1)
                  CALL chrdel(i, epos, pbuff1)
                  epos = epos - 3
                  xpos = 999
                  ipos = ipos - 3
               END IF

               !             now we are ready to actually try to read the year
               READ(buff, pbuff, ERR=99999) yr4
               IF (yr4 >= 100) Crddat(1) = yr4

            END IF
         END IF
      END IF
   END IF

   RETURN
   !       end of file was found
   300 Endf = 1

   99999 CONTINUE
END SUBROUTINE seqrd
