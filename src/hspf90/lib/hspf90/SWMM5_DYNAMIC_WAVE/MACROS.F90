MODULE macros
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !-----------------------------------------------------------------------------
   !   macros.h
   !
   !   Project: EPA SWMM5
   !   Version: 5.0
   !   Date:    6/19/07   (Build 5.0.010)
   !   Author:  L. Rossman
   !-----------------------------------------------------------------------------
CONTAINS
   !--------------------------------------------------
   ! Macro to test for successful allocation of memory
   !--------------------------------------------------
   !#define  MEMCHECK(x)  (((x) == NULL) ? 101 : 0 )

   !--------------------------------------------------
   ! Macro to free a non-null pointer
   !--------------------------------------------------
   !#define  FREE(x) { if (x) { free(x); x = NULL; } }

   !---------------------------------------------------
   ! Conversion macros to be used in place of functions
   !---------------------------------------------------
   !#define ABS(x)   (((x)<0) ? -(x) : (x))          /* absolute value of x   */
   !#define MIN(x,y) (((x)<=(y)) ? (x) : (y))        /* minimum of x and y    */
   !#define MAX(x,y) (((x)>=(y)) ? (x) : (y))        /* maximum of x and y    */
   !#define MOD(x,y) ((x)%(y))                       /* x modulus y           */
   !#define LOG10(x) ((x) > 0.0 ? log10((x)) : (x))  /* safe log10 of x       */
   FUNCTION log10safe(X)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      ! Function and Dummy argument declarations
      !
      REAL :: log10safe
      REAL(KIND=REAL64), INTENT(IN) :: X
      !
      ! End of declarations
      !
      IF (X > 0.0) THEN
         log10safe = REAL(log10(X), KIND=KIND(log10safe))
      ELSE
         log10safe = REAL(X, KIND=KIND(log10safe))
      END IF
   END FUNCTION log10safe


   !#define SQR(x)   ((x)*(x))                       /* x-squared             */
   FUNCTION sqr(X)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      ! Function and Dummy argument declarations
      !
      REAL :: sqr
      REAL(KIND=REAL64), INTENT(IN) :: X
      !
      ! End of declarations
      !
      sqr = REAL(X * X, KIND=KIND(sqr))
   END FUNCTION sqr


   !#define SGN(x)   (((x)<0) ? (-1) : (1))          /* sign of x             */
   FUNCTION sgn(X)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: sgn
      REAL(KIND=REAL64), INTENT(IN) :: X
      !
      ! End of declarations
      !
      IF (X < 0) THEN
         sgn = -1
      ELSE
         sgn = 1
      END IF
   END FUNCTION sgn


   !#define SIGN(x,y) ((y) >= 0.0 ? abs(x) : -abs(x))

   !* uppercase char of x   *!
   !#define UCHAR(x) (((x) >= 'a' && (x) <= 'z') ? ((x)&~32) : (x))
   FUNCTION uchar(X)
      !
      ! Function and Dummy argument declarations
      !
      CHARACTER(1) :: uchar
      CHARACTER(1), INTENT(IN) :: X
      !
      ! Local variable declarations
      !
      INTEGER :: j
      !
      ! End of declarations
      !
      j = iachar(X)
      IF (j >= iachar("a") .AND. j <= iachar("z")) THEN
         uchar = achar(iachar(X) - 32)
      ELSE
         uchar = X
      END IF
   END FUNCTION uchar

   !#define ARRAY_LENGTH(x) (sizeof(x)/sizeof(x[0])) /* length of array x     */

   !-------------------------------------------------
   ! Macro to evaluate function x with error checking
   !-------------------------------------------------
   !#define CALL(x) (ErrorCode = ((ErrorCode>0) ? (ErrorCode) : (x)))

END MODULE macros
