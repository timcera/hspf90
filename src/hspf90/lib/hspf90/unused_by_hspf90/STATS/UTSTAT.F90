!!proprietary or closed source code
!

FUNCTION srmax(Nval, X)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nval
   REAL :: srmax
   REAL, INTENT(IN), DIMENSION(Nval) :: X
   !
   ! Local variable declarations
   !
   INTEGER :: i
   REAL :: xmax
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine determines the maximum value from an array.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     NVAL   - number of values to check
   !     X      - array of values

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   xmax = -1.0E20
   DO i = 1, Nval
      IF (X(i) > xmax) xmax = X(i)
   END DO

   srmax = xmax

END FUNCTION srmax


!!proprietary or closed source code

FUNCTION srmin(Nval, X)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nval
   REAL :: srmin
   REAL, INTENT(IN), DIMENSION(Nval) :: X
   !
   ! Local variable declarations
   !
   INTEGER :: i
   REAL :: xmin
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine determines the minimum value from an array.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     NVAL   - number of values to check
   !     X      - array of values

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   xmin = 1.0E20
   DO i = 1, Nval
      IF (X(i) < xmin) xmin = X(i)
   END DO

   srmin = xmin

END FUNCTION srmin


!!proprietary or closed source code

FUNCTION simax(Nval, Ix)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nval
   INTEGER :: simax
   INTEGER, INTENT(IN), DIMENSION(Nval) :: Ix
   !
   ! Local variable declarations
   !
   INTEGER :: i, imax
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine determines the maximum value from an array.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     NVAL   - number of values to check
   !     IX     - array of values

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   imax = -100000000
   DO i = 1, Nval
      IF (Ix(i) > imax) imax = Ix(i)
   END DO

   simax = imax

END FUNCTION simax


!!proprietary or closed source code

FUNCTION simin(Nval, Ix)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nval
   INTEGER :: simin
   INTEGER, INTENT(IN), DIMENSION(Nval) :: Ix
   !
   ! Local variable declarations
   !
   INTEGER :: i, imin
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine determines the maximum value from an array.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     NVAL   - number of values to check
   !     IX     - array of values

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   imin = 100000000
   DO i = 1, Nval
      IF (Ix(i) < imin) imin = Ix(i)
   END DO

   simin = imin

END FUNCTION simin


!!proprietary or closed source code

FUNCTION sdmax(Nval, Dx)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nval
   REAL(KIND=REAL64) :: sdmax
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Nval) :: Dx
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: dmax
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine determines the maximum value from an array.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     NVAL   - number of values to check
   !     DX     - array of values

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   dmax = -1.0D20
   DO i = 1, Nval
      IF (Dx(i) > dmax) dmax = Dx(i)
   END DO

   sdmax = dmax

END FUNCTION sdmax


!!proprietary or closed source code

FUNCTION sdmin(Nval, Dx)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nval
   REAL(KIND=REAL64) :: sdmin
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Nval) :: Dx
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: dmin
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine determines the maximum value from an array.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     NVAL   - number of values to check
   !     DX     - array of values

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   dmin = 1.0D20
   DO i = 1, Nval
      IF (Dx(i) < dmin) dmin = Dx(i)
   END DO

   sdmin = dmin

END FUNCTION sdmin


!!proprietary or closed source code

FUNCTION wilfrt(Sku, Zeta, Errflg)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: wilfrt
   REAL, INTENT(IN) :: Sku
   REAL, INTENT(IN) :: Zeta
   INTEGER, INTENT(OUT) :: Errflg
   !
   ! Local variable declarations
   !
   REAL :: a, ask, b, fmu, g, h, sig, z
   REAL, SAVE :: skutol
   EXTERNAL wilfrs
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     WILFRT -- WILSON-HILFERTY REVISED TRANSFORM
   !     PURPOSE -- APPROXIMATE TRANSFORMATION OF GAUSSIAN PERCENTAGE POINT
   !        INTO STANDARDIZED PEARSON TYPE III.   THIS VERSION REPRODUCES
   !        CORRECT MEAN, VARIANCE, SKEW AND LOWER BOUND OF STANDARDIZED
   !        PEARSON-III AT SKEWS UP TO 9.0 AT LEAST.  DIFFERENCES BETWEEN
   !        WILFRT PERCENTAGE POINTS AND HARTERS TABLES ARE OF THE ORDER OF
   !        A FEW HUNDREDTHS OF A STD. DEVIATION, EXCEPT IN EXTREME POSITIV
   !        TAIL (95% OR SO) WHERE ERROR IS OF ORDER OF TENTHS IN MAGNI-
   !        TUDE BUT ABOUT 3% IN RELATIVE MAG.
   !     USAGE --      X=WILFRT(SKEW,ZETA)*STDDEV+AMEAN
   !        SKEW IS INPUT SKEW, MAY BE ZERO OR NEGATIVE OR POSITIVE.
   !              IF ABS(SKEW) IS GREATER THAN 9.75, 9.75 IS USED.
   !        ZETA IS STANDARD GAUSSIAN VARIATE.   FOR EXAMPLE, GAUSSB(IRAN)
   !              YIELDS RANDOM NOS WHILE GAUSAB(PROB) YIELDS THE
   !              PROB-TH QUANTILE.
   !        STDDEV AND AMEAN ARE DESIRED VALUES OF STD DEVIATION AND
   !              MEAN, IF DIFFERENT FROM ONE AND ZERO.
   !     NOTE -- EACH INPUT SKEW VALUE IS COMPARED WITH PREVIOUS INPUT
   !        VALUE. IF DIFFERENT BY MORE THAN 0.0003, TABLE LOOKUP OF NEW
   !        PARAMETERS TAKES PLACE.  THEREFORE, CHAGE THE INPUT SKEW
   !        AS SELDOM AS POSSIBLE.
   !     WKIRBY  72-02-25
   !     REVISED 73-02-09   TO ACCEPT ZERO SKEW.
   !     REF -- W.KIRBY, COMPUTER-ORIENTED WILSON-HILFERTY TRANSFORMATION..
   !         WATER RESOUR RESCH 8(5)1251-4, OCT 72.
   !     REV 6/83 WK FOR PRIME ---- SAVE STTMNT ----
   !     REV 7/86 BY AML TO OSW CODING CONVENTION

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SKU     - ?????
   !     ZETA    - ?????
   !     ERRFLG  - ?????

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA skutol/0.0003/

   !     + + + END SPECIFICATIONS + + +

   !     FIRST TIME THRU OR NEW SKU (SKEW)
   ask = abs(Sku)
   IF (ask >= skutol) THEN
      !       NONZERO SKEW
      CALL wilfrs(ask, g, h, a, b, Errflg)
      sig = g * 0.1666667
      fmu = 1.0 - sig * sig
      IF (Sku < 0.0) THEN
         sig = -sig
         a = -a
      END IF
      z = fmu + sig * Zeta
      IF (z < h) z = h
      wilfrt = a * (z * z * z - b)
   ELSE
      !       ZERO SKEW
      wilfrt = Zeta
   END IF

END FUNCTION wilfrt


!!proprietary or closed source code

SUBROUTINE wilfrv(Sku, Zeta, Nz, Errflg)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nz
   REAL, INTENT(IN) :: Sku
   REAL, INTENT(INOUT), DIMENSION(Nz) :: Zeta
   INTEGER, INTENT(OUT) :: Errflg
   !
   ! Local variable declarations
   !
   REAL :: a, ask, b, fmu, g, h, sig
   INTEGER :: i
   REAL, SAVE :: skutol
   EXTERNAL wilfrs
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     WILFRT -- WILSON-HILFERTY REVISED TRANSFORM
   !     PURPOSE -- APPROXIMATE TRANSFORMATION OF GAUSSIAN PERCENTAGE POINT
   !        INTO STANDARDIZED PEARSON TYPE III.   THIS VERSION REPRODUCES
   !        CORRECT MEAN, VARIANCE, SKEW AND LOWER BOUND OF STANDARDIZED
   !        PEARSON-III AT SKEWS UP TO 9.0 AT LEAST.  DIFFERENCES BETWEEN
   !        WILFRT PERCENTAGE POINTS AND HARTERS TABLES ARE OF THE ORDER OF
   !        A FEW HUNDREDTHS OF A STD. DEVIATION, EXCEPT IN EXTREME POSITIV
   !        TAIL (95% OR SO) WHERE ERROR IS OF ORDER OF TENTHS IN MAGNI-
   !        TUDE BUT ABOUT 3% IN RELATIVE MAG.
   !     USAGE --      X=WILFRT(SKEW,ZETA)*STDDEV+AMEAN
   !        SKEW IS INPUT SKEW, MAY BE ZERO OR NEGATIVE OR POSITIVE.
   !              IF ABS(SKEW) IS GREATER THAN 9.75, 9.75 IS USED.
   !        ZETA IS STANDARD GAUSSIAN VARIATE.   FOR EXAMPLE, GAUSSB(IRAN)
   !              YIELDS RANDOM NOS WHILE GAUSAB(PROB) YIELDS THE
   !              PROB-TH QUANTILE.
   !        STDDEV AND AMEAN ARE DESIRED VALUES OF STD DEVIATION AND
   !              MEAN, IF DIFFERENT FROM ONE AND ZERO.
   !     NOTE -- EACH INPUT SKEW VALUE IS COMPARED WITH PREVIOUS INPUT
   !        VALUE. IF DIFFERENT BY MORE THAN 0.0003, TABLE LOOKUP OF NEW
   !        PARAMETERS TAKES PLACE.  THEREFORE, CHAGE THE INPUT SKEW
   !        AS SELDOM AS POSSIBLE.
   !     WKIRBY  72-02-25
   !     REVISED 73-02-09   TO ACCEPT ZERO SKEW.
   !     REF -- W.KIRBY, COMPUTER-ORIENTED WILSON-HILFERTY TRANSFORMATION..
   !         WATER RESOUR RESCH 8(5)1251-4, OCT 72.
   !     REV 6/83 WK FOR PRIME ---- SAVE STTMNT ----
   !     REV 7/86 BY AML TO OSW CODING CONVENTION

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SKU    - ?????
   !     ZETA   - ?????
   !     NZ     - ?????
   !     ERRFLG - ?????

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA skutol/0.0003/

   !     + + + END SPECIFICATIONS + + +

   !     FIRST TIME THRU OR NEW SKU (SKEW)
   ask = abs(Sku)
   IF (ask >= skutol) THEN
      !       NONZERO SKEW
      CALL wilfrs(ask, g, h, a, b, Errflg)
      sig = g * 0.1666667
      fmu = 1.0 - sig * sig
      IF (Sku < 0.0) THEN
         sig = -sig
         a = -a
      END IF
   END IF

   DO i = 1, Nz
      Zeta(i) = a * (max1(h, fmu + sig * Zeta(i))**3 - b)
   END DO

END SUBROUTINE wilfrv


!!proprietary or closed source code

SUBROUTINE wilfrs(Sk, G, H, A, B, Errflg)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Sk
   REAL, INTENT(OUT) :: G
   REAL, INTENT(OUT) :: H
   REAL, INTENT(OUT) :: A
   REAL, INTENT(OUT) :: B
   INTEGER, INTENT(OUT) :: Errflg
   !
   ! Local variable declarations
   !
   INTEGER :: flag, i, k
   REAL, DIMENSION(80), SAVE :: half1, half2
   INTEGER, SAVE :: nroz
   REAL :: p, q, tog
   REAL, DIMENSION(4) :: row
   REAL :: s
   REAL, DIMENSION(40) :: sa
   REAL, DIMENSION(40, 4) :: table
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     COMPUTES PARAMETERS USED BY WILFRT TRANSFORMATIN
   !     USES APPROX FORMULA AND CORRECTION TERMS PREPARED FROM
   !     ROUTINE WHMPP (E443-5).  WKIRBY  FEB72
   !     PARAMETERS RETURNED TO WILFRT ARE INTENDED TO MAKE
   !     WILFRT A STANDARDIZED R.V.  (MEAN=0,STDEV=1) WITH
   !     SPECIFIED SKEW AND CORRECT LOWER BOUND
   !     REVISED CALC OF CORRECTION TABLE  72-03-03 WK

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SK     - ?????
   !     G      - ?????
   !     H      - ?????
   !     A      - ?????
   !     B      - ?????
   !     ERRFLG - 0 - ok
   !              1 - excessive skew truncated

   !     + + + SAVE VARIABLES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(row, s), (table, sa, half1), (table(1, 3), half2)

   !     + + + DATA INITIALIZATIONS + + +
   DATA nroz/40/
   DATA half1/0.0, 0.250000, 0.500000, 0.750000, 1.000000, 1.250000, 1.500000, 1.750000, 2.000000, &
         2.250000, &
         & 2.500000, 2.750000, 3.000000, 3.250000, 3.500000, 3.750000, 4.000000, 4.250000, &
         & 4.500000, 4.750000, 5.000000, 5.250000, 5.500000, 5.750000, 6.000000, 6.250000, 6.500000&
         , &
         & 6.750000, 7.000000, 7.250000, 7.500000, 7.750000, 8.000000, 8.250000, 8.500000, 8.750000&
         , &
         & 9.000000, 9.250000, 9.500000, 9.750000, 0.0, -0.000144, -0.001137, -0.003762, &
         & -0.008674, -0.011555, -0.010076, -0.006049, -0.000921, 0.004189, 0.008515, &
         & 0.011584, 0.013139, 0.013122, 0.010945, 0.007546, 0.002767, -0.003181, -0.010089, &
         & -0.017528, -0.025476, -0.033609, -0.042434, -0.050525, -0.058192, -0.065221, &
         & -0.071410, -0.076638, -0.080655, -0.083349, -0.084584, -0.084203, -0.082089, &
         & -0.078126, -0.072165, -0.064188, -0.054059, -0.041633, -0.027005, -0.010188/
   DATA half2/0.0, 0.004614, 0.009159, 0.013553, 0.017753, 0.021764, 0.025834, 0.030406, 0.035710, &
         0.041730, &
         & 0.048321, 0.055309, 0.062538, 0.069873, 0.077334, 0.084682, 0.091926, 0.099028, &
         & 0.105967, 0.112695, 0.119245, 0.106551, 0.095488, 0.085671, 0.076990, 0.069290, 0.062443&
         , &
         & 0.056349, 0.050908, 0.046047, 0.041702, 0.037815, 0.034339, 0.031229, 0.028445, 0.025964&
         , &
         & 0.023753, 0.021782, 0.020043, 0.018528, 0.0, 0.0, -0.000001, -0.000004, -0.000021, &
         & -0.000075, -0.000190, -0.000326, -0.000317, 0.000116, 0.000434, 0.000116, &
         & -0.000464, -0.000981, -0.001165, -0.000743, 0.000435, 0.002479, 0.005462, 0.009353, &
         0.014206, &
         0.019964, 0.026829, 0.034307, 0.042495, 0.051293, 0.060593, 0.070324, 0.080332, &
         & 0.090532, 0.100831, 0.111114, 0.121283, 0.131245, 0.140853, 0.150120, 0.158901, 0.167085&
         , &
         & 0.174721, 0.181994/

   !     + + + END SPECIFICATIONS + + +

   s = Sk
   k = 1
   flag = 0
   Errflg = 0
   i = 1
   Loop_1_1: DO
      !     loop from 2 to NROZ
      i = i + 1
      IF (sa(i) > s) flag = 1
      k = i - 1
      IF (i >= nroz .OR. flag/=0) THEN

         IF (flag == 0) THEN
            Errflg = 1
            DO i = 1, 4
               row(i) = table(nroz, i)
            END DO
         ELSE
            p = (s - sa(k)) / (sa(k + 1) - sa(k))
            q = 1.0 - p
            DO i = 2, 4
               row(i) = q * table(k, i) + p * table(k + 1, i)
            END DO
         END IF

         G = s + row(2)
         IF (s > 1.0) G = G - 0.063 * (s - 1.0)**1.85
         tog = 2.0 / s
         q = tog
         IF (q < 0.4) q = 0.4
         A = q + row(3)
         q = 0.12 * (s - 2.25)
         IF (q < 0.0) q = 0.0
         B = 1.0 + q * q + row(4)
         IF ((B - tog / A) < 0.0) STOP "WILFRS"
         H = (B - tog / A)**0.3333333
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE wilfrs


!!proprietary or closed source code

FUNCTION stutp(X, Ndf)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: stutp
   REAL, INTENT(IN) :: X
   INTEGER, INTENT(IN) :: Ndf
   !
   ! Local variable declarations
   !
   REAL :: a, b, t, y, z
   REAL, EXTERNAL :: gauscf
   INTEGER :: j, nn
   REAL, SAVE :: rhpi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     STUDENT T PROBABILITY
   !     STUTP = PROB( STUDENT T WITH N DEG FR  .LT.  X )
   !     NOTE  -  PROB(ABS(T).GT.X) = 2.*STUTP(-X,N) (FOR X .GT. 0.)
   !     SUBPGM USED - GAUSCF
   !     REF - G.W. HILL, ACM ALGOR 395, OCTOBER 1970.
   !     USGS - WK 12/79.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     X      - ?????
   !     NDF    - number of degrees of freedom

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA rhpi/0.63661977/

   !     + + + END SPECIFICATIONS + + +

   stutp = 0.5
   IF (Ndf >= 1) THEN

      nn = Ndf
      z = 1.0
      t = X**2
      y = t / nn
      b = 1.0 + y

      IF (nn >= 20 .AND. t < nn .OR. nn > 200) THEN
         !         ( OR IF NN NON-INTEGER)
         !         ASYMPTOTIC SERIES FOR LARGE OR NONINTEGER N
         IF (y > 1E-6) y = log(b)
         a = nn - 0.5
         b = 48.0 * a**2
         y = a * y
         y = (((((-0.4 * y - 3.3) * y - 24.0) * y - 85.5) / &
               (0.8 * y**2 + 100.0 + b) + y + 3.0) / b + 1.0) * sqrt(y)
         stutp = gauscf(-y)
         IF (X > 0.0) stutp = 1.0 - stutp
      ELSE

         IF (nn < 20 .AND. t < 4.0) THEN
            !           NESTED SUMMATION OF COSINE SERIES
            y = sqrt(y)
            a = y
            IF (nn == 1) a = 0.0
         ELSE

            !           TAIL SERIES FOR LARGE T
            a = sqrt(b)
            y = a * nn
            j = 0
            Loop_1_1: DO
               j = j + 2
               IF (abs(a - z) <= 0.0) THEN
                  nn = nn + 2
                  z = 0.0
                  y = 0.0
                  a = -a
                  EXIT Loop_1_1
               ELSE
                  z = a
                  y = y * (j - 1) / (b * j)
                  a = a + y / (nn + j)
               END IF
            END DO Loop_1_1
         END IF
         Loop_1_2: DO

            nn = nn - 2
            IF (nn > 1) a = (nn - 1) / (b * nn) * a + y
            IF (nn <= 1) THEN

               IF (nn == 0) THEN
                  a = a / sqrt(b)
               ELSE
                  a = (atan(y) + a / b) * rhpi
               END IF

               stutp = 0.5 * (z - a)
               IF (X > 0.0) stutp = 1.0 - stutp
               EXIT Loop_1_2
            END IF
         END DO Loop_1_2
      END IF
   END IF

END FUNCTION stutp


!!proprietary or closed source code

FUNCTION hartp1(Shk, V)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: hartp1
   REAL, INTENT(IN) :: Shk
   REAL, INTENT(IN), DIMENSION(31) :: V
   !
   ! Local variable declarations
   !
   REAL :: dv, hartp
   INTEGER :: i, ib, ie
   REAL, DIMENSION(31), SAVE :: prob
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This function looks up the SHK-th quantile (standardized deviate
   !     with non-exceedence probability p) of the standardized Pearson
   !     Type III distribution tabulated in the vector V.  The vector V
   !     must have been filled by a prior call to HARTIV.  The value of
   !     P must be between 0.0001 and 0.9999.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SHK    - quantile of Pearson Type III distribution
   !     V      - vector of skew-interpolated Harter K values from HARTIV

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !     HARTER TABULAR PROBABILITIES OR  GAUSSIAN DEVIATES -------------
   DATA prob/0.00010, 0.00050, 0.00100, 0.00200, 0.00500, 0.01000, 0.02000, 0.02500, 0.04000, &
         & 0.05000, 0.10000, 0.20000, 0.30000, 0.40000, 0.429624, 0.50000, 0.570376, 0.60000, &
         & 0.70000, 0.80000, 0.90000, 0.95000, 0.96000, 0.97500, 0.98000, 0.99000, 0.99500, 0.99800&
         , &
         & 0.99900, 0.99950, 0.99990/

   !     + + + END SPECIFICATIONS + + +
   !     G387 - LOOK UP K OR P IN HARTERS TABLES.  WKIRBY 9/76.
   !     HARTK  - LOOKUP STDIZED HARTER K AT CUMULATIVE PROB P
   !     HARTP  - LOOKUP CUM (NONEXCEED) PROB P AT STDIZED HARTER K
   !     V      - VECTOR OF SKEW-INTERPOLATED HARTER K VALUES (FROM HARTIV)
   !     6/78 WK -- USING LOCAL NOT HARTAB COPY OF HARTER TAB PROBS/GAUSS DEV.

   IF (Shk > V(31) .OR. Shk < V(1)) THEN
      hartp = 1.0
      IF (Shk < V(1)) hartp = 0.0
   ELSE
      ib = 2
      IF (Shk >= V(16)) ib = 17
      ie = ib + 13
      DO i = ib, ie
         IF (Shk < V(i)) GOTO 50
      END DO
      i = ib + 14
      50 dv = V(i) - V(i - 1)
      IF (abs(dv) > 1.0E-20) THEN
         hartp = prob(i - 1) + (Shk - V(i - 1)) * (prob(i) - prob(i - 1)) / dv
      ELSE
         hartp = prob(i)
      END IF
      IF (abs(V(1) - V(31)) < 1.0E-20) THEN
         hartp = 1.0
         IF (Shk < V(1)) hartp = 0.0
      END IF
   END IF

   hartp1 = hartp

END FUNCTION hartp1


!!proprietary or closed source code

FUNCTION hartak(P, V)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: hartak
   REAL, INTENT(IN) :: P
   REAL, INTENT(IN), DIMENSION(27) :: V
   !
   ! Local variable declarations
   !
   REAL, SAVE :: huge
   INTEGER :: i, ib, ie
   REAL, DIMENSION(27), SAVE :: prob
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     REV 11/85 WK FOR WATSTORE PGM A193 -- TO USE OLD 27-QUANTILE VERSION
   !     VERSION OF HARTERS TABLES INCLUDED IN A193.  USED IN COND.PROB
   !     ADJ. IN

   !     G387 - LOOK UP K OR P IN HARTERS TABLES.  WKIRBY 9/76.
   !     HARTAK  - LOOKUP STDIZED HARTER K AT CUMULATIVE PROB P
   !     HARTAP  - LOOKUP CUM (NONEXCEED) PROB P AT STDIZED HARTER K
   !     V       - VECTOR OF SKEW-INTERPOLATED HARTER K VALUES (FROM
   !               HARTIV)
   !     6/78 WK -- USUNG LOCAL NOT HARTAB COPY OF HARTER TAB PROBS/GAUSS
   !                DEV.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     P      - ?????
   !     V      - ?????

   !     + + + LOCAL VARIABLES + + +

   !  HARTER TABULAR PROBABILITIES (OLD 27-QUANTILE VERSION)  --------

   !     + + + DATA INITIALIZATIONS + + +
   DATA prob/0.00010, 0.00050, 0.00100, 0.00500, 0.01000, 0.02000, 0.02500, 0.04000, 0.05000, &
         & 0.10000, 0.20000, 0.30000, 0.40000, 0.50000, 0.60000, 0.70000, 0.80000, 0.90000, 0.95000&
         , &
         & 0.96000, 0.97500, 0.98000, 0.99000, 0.99500, 0.99900, 0.99950, 0.99990/
   DATA huge/31.0/

   !     + + + END SPECIFICATIONS + + +

   IF (P > prob(27) .OR. P < prob(1)) THEN
      !     RETURN + OR - INFINITY (HUGE) IF OUT OF RANGE OF PROB
      hartak = huge
      IF (P < prob(1)) hartak = -huge
      RETURN
   ELSE
      ib = 2
      IF (P >= 0.5) ib = 15
      ie = ib + 11
      DO i = ib, ie
         IF (P < prob(i)) GOTO 100
      END DO
      i = ib + 12
   END IF
   100 hartak = V(i - 1) + (P - prob(i - 1)) * (V(i) - V(i - 1)) / (prob(i) - prob(i - 1))
   RETURN
END FUNCTION hartak


!!proprietary or closed source code

FUNCTION hartap(Shk, V)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: hartap
   REAL, INTENT(IN) :: Shk
   REAL, INTENT(IN), DIMENSION(27) :: V
   !
   ! Local variable declarations
   !
   REAL :: dv
   INTEGER :: i, ib, ie
   REAL, DIMENSION(27), SAVE :: prob
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !  REV 11/85 WK FOR WATSTORE PGM A193 -- TO USE OLD 27-QUANTILE VERSION
   !        OF HARTERS TABLES INCLUDED IN A193.   USED IN COND.PROB ADJ. IN

   !  G387 - LOOK UP K OR P IN HARTERS TABLES.  WKIRBY 9/76.
   !  HARTAK  - LOOKUP STDIZED HARTER K AT CUMULATIVE PROB P
   !  HARTAP  - LOOKUP CUM (NONEXCEED) PROB P AT STDIZED HARTER K
   !  V      - VECTOR OF SKEW-INTERPOLATED HARTER K VALUES (FROM HARTIV)
   !  6/78 WK -- USING LOCAL NOT HARTAB COPY OF HARTER TAB PROBS/GAUSS DEV.
   !  HARTER TABULAR PROBABILITIES (OLD 27-QUANTILE VERSION)  --------

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SHK    -
   !     V      -

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA prob/0.00010, 0.00050, 0.00100, 0.00500, 0.01000, 0.02000, 0.02500, 0.04000, 0.05000, &
         & 0.10000, 0.20000, 0.30000, 0.40000, 0.50000, 0.60000, 0.70000, 0.80000, 0.90000, 0.95000&
         , &
         & 0.96000, 0.97500, 0.98000, 0.99000, 0.99500, 0.99900, 0.99950, 0.99990/

   !     + + + END SPECIFICATIONS + + +

   IF (Shk <= V(27) .AND. Shk >= V(1)) THEN
      ib = 2
      IF (Shk >= V(16)) ib = 15
      ie = ib + 11
      DO i = ib, ie
         IF (Shk < V(i)) GOTO 50
      END DO
      i = ib + 12
      50 dv = V(i) - V(i - 1)
      IF (abs(dv) <= 0.0) THEN
         hartap = prob(i)
         IF (abs(V(1) - V(27)) > 0.0) RETURN
      ELSE
         hartap = prob(i - 1) + (Shk - V(i - 1)) * (prob(i) - prob(i - 1)) / dv
         RETURN
      END IF
   END IF
   hartap = 1.0
   IF (Shk < V(1)) hartap = 0.0
END FUNCTION hartap


!!proprietary or closed source code

SUBROUTINE stvrsn
   IMPLICIT NONE (TYPE, EXTERNAL)

   !     + + + PURPOSE + + +
   !     Dummy routine to include unix what version information for the
   !     stats library.

   !     + + + LOCAL VARIABLES + + +
   CHARACTER(LEN=64) :: versn

   !     + + + END SPECIFICATIONS + + +

   INCLUDE 'FVERSN.INC'

END SUBROUTINE stvrsn


!!proprietary or closed source code

FUNCTION hartp(Shk, V)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: hartp
   REAL, INTENT(IN) :: Shk
   REAL, INTENT(IN), DIMENSION(31) :: V
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: hartp2
   REAL :: tmp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This function looks up the SHK-th quantile (standardized deviate
   !     with non-exceedence probability p) of the standardized Pearson
   !     Type III distribution tabulated in the vector V.  The vector V
   !     must have been filled by a prior call to HARTIV.  The value of
   !     P must be between 0.0001 and 0.9999.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SHK    - quantile of Pearson Type III distribution
   !     V      - vector of skew-interpolated Harter K values from HARTIV

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   tmp = hartp2(Shk, V)
   hartp = tmp

END FUNCTION hartp


!!proprietary or closed source code

FUNCTION hartp2(Shk, V)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: hartp2
   REAL, INTENT(IN) :: Shk
   REAL, INTENT(IN), DIMENSION(31) :: V
   !
   ! Local variable declarations
   !
   REAL :: dv, hartp
   REAL, EXTERNAL :: gauscf
   REAL, SAVE :: huge
   INTEGER :: i, ib, ie
   REAL, DIMENSION(31), SAVE :: prob
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This function looks up the P-th quantile (standardized deviate
   !     with non-exceedence probability p) of the standardized Pearson
   !     Type III distribution tabulated in the vector V.  The vector V
   !     must have been filled by a prior call to HARTIV.  The value of
   !     P must be between 0.0001 and 0.9999.

   !     HARTK2 /HARTP2 -- Look up K or P in Harter tables using probability-
   !                    scale interpolation in P (rather than simple linear
   !                    as in HARTK/P).  WK 7/90. AML 12/93 (coding convention)
   !     Based on HARTK routine.  The table of tabular probabilities in HARTK
   !     is replaced by corresponding STD Normal deviates.   The input
   !     probability
   !     PA IN HARTK IS CONVERTED TO STD NORMAL DEVIATE BEFORE LINEAR INTERPOLATION
   !     IS DONE.   IN HARTK2, LINEAR INTERPOLATION WITH RESPECT TO K-VALUES
   !     YIELDS A STD NORMAL DEVIATE VALUE, WHICH IS CONVERTED TO PROBABILITY
   !     FOR RETURN AS FUNCTION VALUE.

   !     G387 - LOOK UP K OR P IN HARTERS TABLES.  WKIRBY 9/76.
   !     HARTK  - LOOKUP STDIZED HARTER K AT CUMULATIVE PROB P
   !     HARTP  - LOOKUP CUM (NONEXCEED) PROB P AT STDIZED HARTER K
   !     V      - VECTOR OF SKEW-INTERPOLATED HARTER K VALUES (FROM HARTIV)
   !     6/78 WK -- USING LOCAL NOT HARTAB COPY OF HARTER TAB PROBS/GAUSS DEV.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     SHK    - quantile of Pearson Type III distribution
   !     V      - vector of skew-interpolated Harter K values (from HARTIV)

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !     HARTER TABULAR PROBABILITIES OR  GAUSSIAN DEVIATES -------------
   DATA prob/ -3.71902, -3.29053, -3.09023, -2.87816, -2.57583, -2.32635, -2.05375, &
         & -1.95996, -1.75069, -1.64485, -1.28155, -0.84162, -0.52440, -0.25335, &
         & -0.17733, 0.0, 0.17733, 0.25335, 0.52440, 0.84162, 1.28155, 1.64485, 1.75069, 1.95996, &
         & 2.05375, 2.32635, 2.57583, 2.87816, 3.09023, 3.29053, 3.71902/
   !aml  E37 changed to E29 for 5/94 compiler
   DATA huge/1E29/

   !     + + + END SPECIFICATIONS + + +

   IF (Shk <= V(31) .AND. Shk >= V(1)) THEN
      ib = 2
      IF (Shk >= V(16)) ib = 17
      ie = ib + 13
      DO i = ib, ie
         IF (Shk < V(i)) GOTO 50
      END DO
      i = ib + 14
      50 dv = V(i) - V(i - 1)
      IF (abs(dv) > 0.0) THEN
         hartp = prob(i - 1) + (Shk - V(i - 1)) * (prob(i) - prob(i - 1)) / dv
         hartp2 = gauscf(hartp)
      ELSE
         hartp = prob(i)
         hartp2 = gauscf(hartp)
         IF (abs(V(1) - V(31)) > 0.0) THEN
            hartp2 = 1.0
            IF (Shk < V(1)) hartp2 = 0.0
         END IF
      END IF
   ELSE
      hartp2 = 1.0
      IF (Shk < V(1)) hartp2 = 0.0
   END IF

END FUNCTION hartp2
