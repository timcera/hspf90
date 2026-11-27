!

SUBROUTINE compfb(Fin1, Fout, Maxrch, Numrch, Tabno, Length, Cumda)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXRAT = 100, MAXROW = 25
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxrch
   INTEGER, INTENT(IN) :: Fin1
   INTEGER, INTENT(IN) :: Fout
   INTEGER, INTENT(IN) :: Numrch
   INTEGER, INTENT(IN), DIMENSION(Maxrch) :: Tabno
   REAL, INTENT(IN), DIMENSION(Maxrch) :: Length
   REAL, INTENT(IN), DIMENSION(Maxrch) :: Cumda
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(MAXRAT) :: area
   INTEGER :: i0, numrat
   INTEGER, DIMENSION(MAXRAT) :: numrow
   REAL, DIMENSION(MAXRAT, MAXROW, 4) :: rat
   EXTERNAL getrat, wrftab
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     do computations to produce ftables, no interaction

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FIN1   - input file unit number
   !     FOUT   - output file unit number, or record number if batch version
   !     MAXRCH - max number of reaches
   !     NUMRCH - actual number of reaches
   !     TABNO  - array of ftable numbers
   !     LENGTH - array of reach lengths
   !     CUMDA  - array of upstream areas for each reach

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0

   !     read the file with the ratings
   CALL getrat(Fin1, MAXRAT, MAXROW, rat, numrat, area, numrow)
   !     close file with ratings
   CLOSE(Fin1)
   IF (numrat >= 0) THEN

      !         start processing
      IF (Numrch > 0) CALL wrftab(Maxrch, MAXRAT, MAXROW, Cumda, area, numrat, i0, Fout, Tabno, &
            & numrow, Numrch, Length, rat)
   END IF

END SUBROUTINE compfb


SUBROUTINE getrat(Fin1, Maxrat, Maxrow, Rat, Numrat, Area, Numrow)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxrat
   INTEGER, INTENT(IN) :: Maxrow
   INTEGER, INTENT(IN) :: Fin1
   REAL, INTENT(INOUT), DIMENSION(Maxrat, Maxrow, 4) :: Rat
   INTEGER, INTENT(OUT) :: Numrat
   REAL, INTENT(OUT), DIMENSION(Maxrat) :: Area
   INTEGER, INTENT(INOUT), DIMENSION(Maxrat) :: Numrow
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, k
   CHARACTER(80) :: line
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine reads rating tables for use in creating
   !     FTABLEs for HSPF input.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FIN1   - Fortran unit number of input file
   !     MAXRAT - maximum number of rating curves that can be used
   !     MAXROW - maximum number of rows in a rating curve
   !     RAT    - array of values in rating curve
   !     NUMRAT - number of rating curves in the file
   !     AREA   - drainage areas at the point in the stream for
   !              the rating curve
   !     NUMROW - number of rows in the rating curve

   !     + + + LOCAL VARIABLES + +

   !     + + + END SPECIFICATIONS + + +

   !     zero out buffers
   DO i = 1, Maxrat
      Numrow(i) = 0
      Area(i) = 0.0
      DO j = 1, Maxrow
         DO k = 1, 4
            Rat(i, j, k) = 0.0
         END DO
      END DO
   END DO

   i = 0
   DO

      READ(Fin1, FMT="(A)", ERR=100, END=200) line
      !       write(*,*) line

      IF (line(1:1) == "c" .OR. line(1:1) == "C" .OR. line(1:1) == "#") THEN
         !         comment line, ignore
      ELSE IF (line(1:1) == "r" .OR. line(1:1) == "R") THEN
         !         new rating, get drainage area
         i = i + 1
         READ(line, FMT = "(1X,F9.0)") Area(i)
         j = 1
         !         read rating records
      ELSE IF (j <= Maxrow) THEN
         !           use new record if array of MAXROW not reached
         READ(line, *, ERR=100)(Rat(i, j, k), k = 1, 4)
         IF (j == 1 .AND. Rat(i, j, 4) > 1E-9) WRITE(99, *) &
               "WARNING: Discharge for first row should" &
               & , " be zero for HSPF FTABLEs."
         Numrow(i) = j
         j = j + 1
      END IF

      IF (i >= Maxrat) GOTO 200
   END DO
   !       WRITE(*,*) 'ERROR reading rating number',I
   100 IF (Numrow(i) <= 1) i = i - 1
   200 Numrat = i

END SUBROUTINE getrat


SUBROUTINE wrftab(Maxrch, Maxrat, Maxrow, Cumda, Area, Numrat, Intact, Fout, Tabno, Numrow, &
      & Numrch, Length, Rat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxrch
   INTEGER, INTENT(IN) :: Maxrat
   INTEGER, INTENT(IN) :: Maxrow
   REAL, INTENT(IN), DIMENSION(Maxrch) :: Cumda
   REAL, INTENT(IN), DIMENSION(Maxrat) :: Area
   INTEGER, INTENT(IN) :: Numrat
   INTEGER, INTENT(IN) :: Intact
   INTEGER, INTENT(IN) :: Fout
   INTEGER, INTENT(IN), DIMENSION(Maxrch) :: Tabno
   INTEGER, INTENT(IN), DIMENSION(Maxrat) :: Numrow
   INTEGER, INTENT(IN) :: Numrch
   REAL, INTENT(IN), DIMENSION(Maxrch) :: Length
   REAL, INTENT(IN), DIMENSION(Maxrat, Maxrow, 4) :: Rat
   !
   ! Local variable declarations
   !
   REAL :: a, achk, adiff, conv, q, s, v
   INTEGER :: i, i0, irat, key, n, ncol
   CHARACTER(64), SAVE :: str1, str2, str3
   CHARACTER(80) :: txt
   EXTERNAL getuci, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     do computations to produce ftables

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MAXRCH - max number of reaches
   !     MAXRAT - max number of rating curves
   !     MAXROW - max number of rows of curve
   !     CUMDA  - array of upstream areas for each reach
   !     AREA   - contributing area to each reach
   !     NUMRAT - number of rating curves
   !     INTACT - interactive version flag
   !     FOUT   - output file unit number, or record number if batch version
   !     TABNO  - array of ftable numbers
   !     NUMROW - number of rows of curves
   !     NUMRCH - actual number of reaches
   !     LENGTH - array of reach lengths
   !     RAT    - rating curves

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA str1/" rows cols                                 ***"/
   DATA str2/"     depth      area    volume   outflow   ***"/
   DATA str3/"      (ft)   (acres) (acre-ft)   (ft3/s)   ***"/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0

   IF (Intact/=1) key = Fout

   !     start processing
   n = 0
   100 n = n + 1
   i = 1
   irat = 1
   adiff = abs(Cumda(n) - Area(1))
   IF (Numrat > 1) THEN
      Loop_1_1: DO
         !         find appropriate rating (closest in drainage area)
         !         to use for Nth reach
         i = i + 1
         achk = abs(Cumda(n) - Area(i))
         IF (achk < adiff) THEN
            adiff = achk
            irat = i
         END IF
         IF (i >= Numrat) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   !       start processing to compute ftable
   ncol = 4
   i = 0
   IF (Intact == 1) THEN
      WRITE(Fout, FMT = "(A,I7)") "  FTABLE", Tabno(n)
      WRITE(Fout, FMT = "(A)") str1
      WRITE(Fout, FMT = "(2I5)") Numrow(irat), ncol
      WRITE(Fout, FMT = "(A)") str2
      WRITE(Fout, FMT = "(A)") str3
   ELSE
      WRITE(txt, FMT = "(A,I7)") "  FTABLE", Tabno(n)
      CALL putuci(txt, i0, key)
      CALL getuci(i0, key, txt)
      WRITE(txt, FMT = "(A)") str1
      CALL putuci(txt, i0, key)
      CALL getuci(i0, key, txt)
      WRITE(txt, FMT = "(2I5)") Numrow(irat), ncol
      CALL putuci(txt, i0, key)
      CALL getuci(i0, key, txt)
      WRITE(txt, FMT = "(A)") str2
      CALL putuci(txt, i0, key)
      CALL getuci(i0, key, txt)
      WRITE(txt, FMT = "(A)") str3
      CALL putuci(txt, i0, key)
      CALL getuci(i0, key, txt)
   END IF
   !       conversion ft-mi to acres and sqft-miles to area-feet
   conv = 5280.0 / 43560.0
   Loop_1_2: DO
      i = i + 1
      s = Rat(irat, i, 1)
      a = Rat(irat, i, 2) * Length(n) * conv
      v = Rat(irat, i, 3) * Length(n) * conv
      q = Rat(irat, i, 4)
      IF (Intact == 1) THEN
         WRITE(Fout, FMT = "(F10.2,F10.3,F10.3,F10.2)") s, a, v, q
      ELSE
         WRITE(txt, FMT = "(F10.2,F10.3,F10.3,F10.2)") s, a, v, q
         CALL putuci(txt, i0, key)
         CALL getuci(i0, key, txt)
      END IF
      IF (i >= Numrow(irat)) THEN
         IF (Intact == 1) THEN
            WRITE(Fout, FMT = "(A,I3)") "  END FTABLE", Tabno(n)
         ELSE
            WRITE(txt, FMT = "(A,I3)") "  END FTABLE", Tabno(n)
            CALL putuci(txt, i0, key)
            CALL getuci(i0, key, txt)
         END IF
         IF (n >= Numrch) EXIT Loop_1_2
         GOTO 100
      END IF
   END DO Loop_1_2

END SUBROUTINE wrftab
