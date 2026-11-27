SUBROUTINE zgintl(Intl, Chintl, Nodata, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXINT = 25
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT) :: Intl
   CHARACTER(*), INTENT(OUT) :: Chintl
   INTEGER, INTENT(OUT) :: Nodata
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(10), DIMENSION(MAXINT), SAVE :: cvals
   INTEGER :: i
   INTEGER(KIND=INT32), DIMENSION(MAXINT), SAVE :: jvals
   INTEGER, DIMENSION(MAXINT), SAVE :: nvals
   !
   ! End of declarations
   !

   !     Get Interval for time series data
   !     Get either a character from a number or visa versa

   !     INPUT:
   !            ISTAT = 1 , GETS INTEGER INTERVAL FROM ALPHA (INTLAL)
   !            ISTAT = 2 , GETS ALPHA INTERVAL FROM INTEGER (INTL)

   !     OUTPUT:
   !         ISTAT = 0, IF REGULAR INTERVAL TIME SERIES DATA
   !         ISTAT = 1, IF IRREGULAR INTERVAL (NO INTERVAL VALUE RETURNED)
   !         ISTAT = -1, DATA OTHER THAN TIME SERIES

   !     INTEGER   JVALS(MAXINT), INTL

   DATA jvals/525600, 43200, 10080, 1440, 720, 480, 360, 240, 180, 120, 60, 30, 20, 15, 10, 5, 4, &
         & 3, 2, 1, -5, -4, -3, -2, -1/
   DATA nvals/100, 120, 522, 366, 62, 93, 124, 186, 248, 372, 744, 48, 72, 96, 144, 288, 360, 480, &
         & 720, 1440, 0, 0, 0, 0, 0/
   DATA cvals/"1YEAR", "1MON", "1WEEK", "1DAY", "12HOUR", "8HOUR", "6HOUR", "4HOUR", "3HOUR", &
         &"2HOUR", "1HOUR", "30MIN", "20MIN", "15MIN", "10MIN", "5MIN", "4MIN", "3MIN", "2MIN", &
         &"1MIN", "IR-CENTURY", "IR-DECADE ", "IR-YEAR  ", "IR-MONTH  ", "IR-DAY    "/

   IF (Istat == 1) THEN

      !     CONVERT ALPHA TO INTEGER INTERVAL
      DO i = 1, MAXINT
         IF (Chintl(1:4) == cvals(i)(1:4)) THEN
            Intl = jvals(i)
            Nodata = nvals(i)
            IF (i >= MAXINT - 4) THEN
               Istat = 1
            ELSE
               Istat = 0
            END IF
            RETURN
         END IF
      END DO
      Istat = -1
      RETURN
   ELSE IF (Istat == 2) THEN

      !     CONVERT INTEGER INTERVAL TO ALPHA
      DO i = 1, MAXINT - 5
         IF (jvals(i) == Intl) THEN
            Chintl = cvals(i)
            Nodata = nvals(i)
            Istat = 0
            RETURN
         END IF
      END DO
      Istat = -1
      RETURN
   END IF
   Istat = -1
   RETURN

END SUBROUTINE zgintl
