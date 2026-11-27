!

SUBROUTINE daanal(Durnam, Dmxlev, Ncint, Rclint, Dmxdur, Ndura, Durat, Dmxlc, Ncrit, Rlclev, &
      & Sdate, Edate, Ssdate, Sedate, Tu, Ts, Dtran, Wdmfl, Dsn, Prfg, Punit, Lcout, &
      & Lcgtlt, Num, Frqnw, Snw, Sqnw, Frqpos, Spos, Sqpos, Frqneg, Sneg, Sqneg, Mnw, &
      & Mpos, Mneg, Ptnw, Ptpos, Ptneg, Pt1nw, Pt1pos, Pt1neg, Frevnw, Frevps, Frevng, &
      & Delt, Max, Minim, Mean, Sumsq, Lctsto)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dmxlev
   INTEGER, INTENT(IN) :: Dmxdur
   INTEGER, INTENT(IN) :: Dmxlc
   CHARACTER(80), INTENT(IN) :: Durnam
   INTEGER, INTENT(IN) :: Ncint
   REAL, INTENT(IN), DIMENSION(Dmxlev) :: Rclint
   INTEGER, INTENT(IN) :: Ndura
   INTEGER, INTENT(IN), DIMENSION(Dmxdur) :: Durat
   INTEGER, INTENT(IN) :: Ncrit
   REAL, INTENT(IN), DIMENSION(Dmxlc, Dmxlev) :: Rlclev
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   INTEGER, INTENT(IN), DIMENSION(2) :: Ssdate
   INTEGER, INTENT(IN), DIMENSION(2) :: Sedate
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(IN) :: Ts
   INTEGER, INTENT(IN) :: Dtran
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Prfg
   INTEGER, INTENT(IN) :: Punit
   INTEGER, INTENT(IN) :: Lcout
   INTEGER, INTENT(IN) :: Lcgtlt
   INTEGER, INTENT(OUT) :: Num
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Frqnw
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Snw
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Sqnw
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Frqpos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Spos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Sqpos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Frqneg
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Sneg
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Sqneg
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Mnw
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Mpos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Mneg
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Ptnw
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Ptpos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Ptneg
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Pt1nw
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Pt1pos
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Pt1neg
   REAL, INTENT(OUT), DIMENSION(Dmxdur) :: Frevnw
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Frevps
   REAL, INTENT(OUT), DIMENSION(Dmxdur, Dmxlev) :: Frevng
   REAL, INTENT(OUT) :: Delt
   REAL, INTENT(OUT) :: Max
   REAL, INTENT(OUT) :: Minim
   REAL, INTENT(OUT) :: Mean
   REAL, INTENT(OUT) :: Sumsq
   INTEGER, INTENT(OUT), DIMENSION(Dmxlc) :: Lctsto
   !
   ! Local variable declarations
   !
   INTEGER :: jtmp, npts, qflag, retcod
   EXTERNAL daanwv, timdif, tsbget, tsbtim, tsbwds
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     do duration analysis

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DURNAM -
   !     DMXLEV -
   !     NCINT  -
   !     RCLINT -
   !     DMXDUR -
   !     NDURA  -
   !     DURAT  -
   !     DMXLC  -
   !     NCRIT  -
   !     RLCLEV -
   !     SDATE  -
   !     EDATE  -
   !     SSDATE -
   !     SEDATE -
   !     TU     -
   !     TS     -
   !     DTRAN  -
   !     WDMFL  -
   !     DSN    -
   !     PRFG   -
   !     PUNIT  -
   !     LCOUT  -
   !     LCGTLT -
   !     NUM    -
   !     FRQNW  -
   !     SNW    -
   !     SQNW   -
   !     FRQPOS -
   !     SPOS   -
   !     SQPOS  -
   !     FRQNEG -
   !     SNEG   -
   !     SQNEG  -
   !     MNW    -
   !     MPOS   -
   !     MNEG   -
   !     PTNW   -
   !     PTPOS  -
   !     PTNEG  -
   !     PT1NW  -
   !     PT1POS -
   !     PT1NEG -
   !     FREVNW -
   !     FREVPS -
   !     FREVNG -
   !     DELT   -
   !     MAX    -
   !     MINIM  -
   !     MEAN   -
   !     SUMSQ  -
   !     LCTSTO -

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL timdif(Sdate, Edate, Tu, Ts, npts)
   !     set time unit parameters for analysis
   qflag = 30
   CALL tsbtim(Tu, Ts, Dtran, qflag)
   !     get data
   jtmp = npts + 1
   CALL tsbwds(Wdmfl, Dsn)
   CALL tsbget(Sdate, npts, YX(jtmp), retcod)
   IF (retcod < 0) THEN
      !       could not retrieve data
      WRITE(99, *) "problem retrieving data from data set ", Dsn
      retcod = 1
   ELSE
      !       got data okay, continue
      CALL daanwv(Durnam, Dmxlev, Ncint, Rclint, Dmxdur, Ndura, Durat, Dmxlc, Ncrit, Rlclev, &
            & Sdate, Edate, Ssdate, Sedate, Tu, Ts, npts, Prfg, Punit, Lcout, Lcgtlt, Num, &
            & Frqnw, Snw, Sqnw, Frqpos, Spos, Sqpos, Frqneg, Sneg, Sqneg, Mnw, Mpos, Mneg, &
            & Ptnw, Ptpos, Ptneg, Pt1nw, Pt1pos, Pt1neg, Frevnw, Frevps, Frevng, Delt, Max, &
            & Minim, Mean, Sumsq, Lctsto)
   END IF

END SUBROUTINE daanal


SUBROUTINE daanwv(Durnam, Dmxlev, Ncint, Rclint, Dmxdur, Ndura, Durat, Dmxlc, Ncrit, Rlclev, &
      & Sdate, Edate, Ssdate, Sedate, Tu, Ts, Npts, Prfg, Punit, Lcout, Lcgtlt, Num, &
      & Frqnw, Snw, Sqnw, Frqpos, Spos, Sqpos, Frqneg, Sneg, Sqneg, Mnw, Mpos, Mneg, &
      & Ptnw, Ptpos, Ptneg, Pt1nw, Pt1pos, Pt1neg, Frevnw, Frevps, Frevng, Delt, Max, &
      & Minim, Mean, Sumsq, Lctsto)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXDUR.INC'
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dmxlev
   INTEGER, INTENT(IN) :: Dmxdur
   INTEGER, INTENT(IN) :: Dmxlc
   CHARACTER(80), INTENT(IN) :: Durnam
   INTEGER :: Ncint
   REAL, INTENT(IN), DIMENSION(Dmxlev) :: Rclint
   INTEGER :: Ndura
   INTEGER, DIMENSION(Dmxdur) :: Durat
   INTEGER :: Ncrit
   REAL, INTENT(IN), DIMENSION(Dmxlc, Dmxlev) :: Rlclev
   INTEGER, DIMENSION(6) :: Sdate
   INTEGER, DIMENSION(6) :: Edate
   INTEGER, INTENT(IN), DIMENSION(2) :: Ssdate
   INTEGER, INTENT(IN), DIMENSION(2) :: Sedate
   INTEGER :: Tu
   INTEGER :: Ts
   INTEGER, INTENT(IN) :: Npts
   INTEGER :: Prfg
   INTEGER :: Punit
   INTEGER :: Lcout
   INTEGER :: Lcgtlt
   INTEGER :: Num
   REAL, DIMENSION(Dmxdur) :: Frqnw
   REAL, DIMENSION(Dmxdur) :: Snw
   REAL, DIMENSION(Dmxdur) :: Sqnw
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Frqpos
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Spos
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Sqpos
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Frqneg
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Sneg
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Sqneg
   REAL, DIMENSION(Dmxdur) :: Mnw
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Mpos
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Mneg
   REAL, DIMENSION(Dmxdur) :: Ptnw
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Ptpos
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Ptneg
   REAL, DIMENSION(Dmxdur) :: Pt1nw
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Pt1pos
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Pt1neg
   REAL, DIMENSION(Dmxdur) :: Frevnw
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Frevps
   REAL, DIMENSION(Dmxdur, Dmxlev) :: Frevng
   REAL :: Delt
   REAL :: Max
   REAL :: Minim
   REAL :: Mean
   REAL :: Sumsq
   INTEGER, DIMENSION(Dmxlc) :: Lctsto
   !
   ! Local variable declarations
   !
   INTEGER :: curneg, curpos, durano, finfg, i, i1, imins, j, jtmp, lasneg, laspos, m, sesfg, &
         & stafg
   INTEGER, DIMENSION(5) :: datim, datime, datims, sesone, sesons
   REAL, DIMENSION(MXDUR, MXLC) :: lcconc
   INTEGER, DIMENSION(MXDUR, MXLC) :: lclev, lctiml, lctsct
   REAL, DIMENSION(MXLEV) :: level
   INTEGER, DIMENSION(MXLEV) :: lgtneg, lgtpos
   INTEGER, DIMENSION(1) :: lgtnw1
   REAL :: sum, value
   INTEGER, DIMENSION(6) :: timnew, tmptim
   INTEGER, DIMENSION(10) :: title
   EXTERNAL durclc, hdatin, timadd, timdif, tsbget, tsbtim, tsbwds
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     do duration analysis, with data values set in yx buffer

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DURNAM -
   !     DMXLEV -
   !     NCINT  -
   !     RCLINT -
   !     DMXDUR -
   !     NDURA  -
   !     DURAT  -
   !     DMXLC  -
   !     NCRIT  -
   !     RLCLEV -
   !     SDATE  -
   !     EDATE  -
   !     NPTS   -
   !     SSDATE -
   !     SEDATE -
   !     TU     -
   !     TS     -
   !     PRFG   -
   !     PUNIT  -
   !     LCOUT  -
   !     LCGTLT -
   !     NUM    -
   !     FRQNW  -
   !     SNW    -
   !     SQNW   -
   !     FRQPOS -
   !     SPOS   -
   !     SQPOS  -
   !     FRQNEG -
   !     SNEG   -
   !     SQNEG  -
   !     MNW    -
   !     MPOS   -
   !     MNEG   -
   !     PTNW   -
   !     PTPOS  -
   !     PTNEG  -
   !     PT1NW  -
   !     PT1POS -
   !     PT1NEG -
   !     FREVNW -
   !     FREVPS -
   !     FREVNG -
   !     DELT   -
   !     MAX    -
   !     MINIM  -
   !     MEAN   -
   !     SUMSQ  -
   !     LCTSTO -

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   !     make extra buckets for out of range data
   m = Ncint + 2
   level(1) = -1.0E30
   level(m) = +1.0E30
   DO i = 1, Ncint
      level(i + 1) = Rclint(i)
   END DO

   !     set up needed arrays
   DO i = 1, MXDUR
      DO j = 1, MXLC
         lcconc(i, j) = Rlclev(j, i)
      END DO
   END DO
   !     convert title
   READ(Durnam, 99001) title

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(10A4)

   !     dummy values
   durano = 0

   !     find delt in minutes
   i = 2
   j = 1
   CALL timdif(Sdate, Edate, i, j, imins)
   Delt = float(imins) / float(Npts)

   !     set dates
   DO i = 1, 5
      datims(i) = Sdate(i)
      datime(i) = Edate(i)
      datim(i) = Sdate(i)
   END DO
   !     convert dates to internal formats
   CALL hdatin(datims(1), datims(2), datims(3), datims(4), datims(5))
   CALL hdatin(datime(1), datime(2), datime(3), datime(4), datime(5))
   CALL hdatin(datim(1), datim(2), datim(3), datim(4), datims(5))
   sesons(2) = Ssdate(1)
   sesons(3) = Ssdate(2)
   sesons(4) = 0
   sesons(5) = 0
   CALL hdatin(sesons(1), sesons(2), sesons(3), sesons(4), sesons(5))
   sesone(2) = Sedate(1)
   sesone(3) = Sedate(2)
   sesone(4) = 0
   sesone(5) = 0
   CALL hdatin(sesone(1), sesone(2), sesone(3), sesone(4), sesone(5))

   !     loop to do analysis
   stafg = 1
   finfg = 0
   DO i = 1, Npts
      !         last time thru
      IF (i == Npts) finfg = 1
      jtmp = Npts + i
      value = YX(jtmp)
      CALL durclc(MXLEV, m, Ncint, MXDUR, Ndura, MXLC, Ncrit, stafg, finfg, Lcout, Punit, Prfg, &
            & title, Delt, durano, datim, value, Durat, level, lclev, lcconc, Lcgtlt, datims, &
            & datime, sesfg, sesons, sesone, curpos, curneg, laspos, lasneg, lgtnw1, lgtpos, &
            & lgtneg, Num, sum, Sumsq, Max, Minim, Frqnw, Snw, Sqnw, Frqpos, Spos, Sqpos, &
            & Frqneg, Sneg, Sqneg, lctiml, lctsct, Lctsto, Mnw, Mpos, Mneg, Ptnw, Ptpos, &
            & Ptneg, Pt1nw, Pt1pos, Pt1neg, Frevnw, Frevps, Frevng, Mean)
      !       need to update current date/time
      tmptim(1) = datim(1)
      tmptim(2) = datim(2)
      tmptim(3) = datim(3)
      tmptim(4) = datim(4)
      tmptim(5) = datim(5)
      tmptim(6) = 0
      CALL timadd(tmptim, Tu, Ts, i1, timnew)
      datim(1) = timnew(1)
      datim(2) = timnew(2)
      datim(3) = timnew(3)
      datim(4) = timnew(4)
      datim(5) = timnew(5)

      stafg = 0
   END DO

END SUBROUTINE daanwv


SUBROUTINE daanst(Npts, Rvals)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Npts
   REAL, INTENT(IN), DIMENSION(Npts) :: Rvals
   !
   ! Local variable declarations
   !
   INTEGER :: i, jtmp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set data values for duration analysis

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NPTS   -
   !     RVALS  -

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Npts
      jtmp = Npts + i
      YX(jtmp) = Rvals(i)
   END DO

END SUBROUTINE daanst
