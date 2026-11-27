MODULE findroot
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !-----------------------------------------------------------------------------
   !   findroot.c
   !
   !   Finds solution of func(x) = 0 using either the Newton-Raphson
   !   method or Ridder's Method.
   !   Based on code from Numerical Recipes in C (Cambridge University
   !   Press, 1992).
   !
   !   Date:     2/22/07
   !   Author:   L. Rossman
   !-----------------------------------------------------------------------------
   !
   !#include <math.h>
   !#include "findroot.h"

   !#define SIGN(a,b) ((b) >= 0.0 ? fabs(a) : -fabs(a)) !fortran has same function SIGN
   !#define MAXIT 60

CONTAINS

   INTEGER FUNCTION findroot_newton(X1, X2, Rts, Xacc, afunc)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !void (*func) (double x, double* f, double* df)
      !
      !  Using a combination of Newton-Raphson and bisection, find the root of a
      !  function func bracketed between x1 and x2. The root, returned in rts,
      !  will be refined until its accuracy is known within +/-xacc. func is a
      !  user-supplied routine, that returns both the function value and the first
      !  derivative of the function. The function returns the number of function
      !  evaluations used or 0 if the maximum allowed iterations were exceeded.
      !
      ! NOTES:
      ! 1. The calling program must insure that the signs of func(x1) and func(x2)
      !    are not the same, otherwise x1 and x2 do not bracket the root.
      ! 2. If func(x1) > func(x2) then the order of x1 and x2 should be
      !    switched in the call to Newton.
      !
      USE headers

      REAL(KIND=REAL64), INTENT(IN) :: X1, X2, Xacc
      REAL(KIND=REAL64), INTENT(INOUT) :: Rts

      INTERFACE afunc1
         SUBROUTINE afunc(x, f, df)
            USE, INTRINSIC :: iso_fortran_env, ONLY: &
                  REAL64
            REAL(KIND=REAL64), INTENT(IN) :: x
            REAL(KIND=REAL64), INTENT(INOUT) :: f, df
         END SUBROUTINE afunc
      END INTERFACE afunc1

      INTEGER, PARAMETER :: MAXIT = 60
      REAL(KIND=REAL64) :: df, dx, dxold, f, x
      REAL(KIND=REAL64) :: mtemp, xhi, xlo
      INTEGER :: j, n
      j = 0
      n = 0

      ! Initialize the "stepsize before last" and the last step.
      x = Rts
      xlo = X1
      xhi = X2
      dxold = abs(X2 - X1)
      dx = dxold
      CALL afunc(x, f, df)
      n = n + 1

      ! Loop over allowed iterations.
      Loop_1_1: DO j = 1, MAXIT
         ! Bisect if Newton out of range or not decreasing fast enough.
         IF ((((x - xhi) * df - f) * ((x - xlo) * df - f) >= 0.0 .OR. (abs(2.0 * f) > abs(dxold * &
               df)))) THEN
            dxold = dx
            dx = 0.5 * (xhi - xlo)
            x = xlo + dx
            IF (xlo == x) EXIT Loop_1_1
            ! Newton step acceptable. Take it.
         ELSE
            dxold = dx
            dx = f / df
            mtemp = x
            x = x - dx
            IF (mtemp == x) EXIT Loop_1_1
         END IF

         ! Convergence criterion.
         IF (abs(dx) < Xacc) EXIT Loop_1_1

         ! Evaluate function. Maintain bracket on the root.
         CALL afunc(x, f, df)
         n = n + 1
         IF (f < 0.0) THEN
            xlo = x
         ELSE
            xhi = x
         END IF
      END DO Loop_1_1
      Rts = x
      IF (n <= MAXIT) THEN
         findroot_newton = n
      ELSE
         findroot_newton = 0
      END IF
   END FUNCTION findroot_newton

   REAL(KIND=REAL64) FUNCTION findroot_ridder(X1, X2, Xacc, func) !double (*func)(double)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      USE headers
      REAL(KIND=REAL64), INTENT(IN) :: X1, X2, Xacc
      INTERFACE afunc
         FUNCTION func(y)
            USE, INTRINSIC :: iso_fortran_env, ONLY: &
                  REAL64
            REAL(KIND=REAL64) :: func
            REAL(KIND=REAL64), INTENT(IN) :: y
         END FUNCTION func
      END INTERFACE afunc

      INTEGER :: j, maxit
      REAL(KIND=REAL64) :: ans, fhi, flo, fm, fnew, s, xhi, xlo, xm, xnew, lval
      maxit = 60

      flo = func(X1)
      fhi = func(X2)
      IF (abs(flo - 0.0) < P_TINY) THEN
         findroot_ridder = X1
         RETURN
      END IF
      IF (abs(fhi - 0.0) < P_TINY) THEN
         findroot_ridder = X2
         RETURN
      END IF
      ans = 0.5 * (X1 + X2)
      IF ((flo > 0.0 .AND. fhi < 0.0) .OR. (flo < 0.0 .AND. fhi > 0.0)) THEN
         xlo = X1
         xhi = X2
         Loop_1_1: DO j = 1, maxit
            xm = 0.5 * (xlo + xhi)
            fm = func(xm)
            s = sqrt(fm * fm - flo * fhi)
            IF (abs(s - 0.0) < P_TINY) THEN
               findroot_ridder = ans
               RETURN
            END IF
            !(flo >= fhi ? 1.0 : -1.0)
            IF (flo >= fhi) THEN
               lval = 1.0
            ELSE
               lval = -1.0
            END IF
            xnew = xm + (xm - xlo) * (lval * fm / s)
            IF (abs(xnew - ans) <= Xacc) EXIT Loop_1_1
            !break
            ans = xnew
            fnew = func(ans)
            IF (sign(fm, fnew)/=fm) THEN
               xlo = xm
               flo = fm
               xhi = ans
               fhi = fnew
            ELSE IF (sign(flo, fnew)/=flo) THEN
               xhi = ans
               fhi = fnew
            ELSE IF (sign(fhi, fnew)/=fhi) THEN
               xlo = ans
               flo = fnew
            ELSE
               findroot_ridder = ans
               RETURN
            END IF
            IF (abs(xhi - xlo) <= Xacc) THEN
               findroot_ridder = ans
               RETURN
            END IF
         END DO Loop_1_1

         findroot_ridder = ans
         RETURN
      END IF
      findroot_ridder = -1.0E20
   END FUNCTION findroot_ridder

END MODULE findroot
