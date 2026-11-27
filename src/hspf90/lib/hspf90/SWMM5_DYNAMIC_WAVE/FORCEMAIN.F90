MODULE forcemain
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   REAL(KIND=REAL64), PARAMETER :: VISCOS = 1.1E-5
   !-----------------------------------------------------------------------------
   !   forcemain.c
   !
   !   Project:  EPA SWMM5
   !   Version:  5.0
   !   Date:     6/19/07   (Build 5.0.010)
   !             2/4/08    (Build 5.0.012)
   !   Author:   L. Rossman
   !
   !   Special Non-Manning Force Main functions
   !-----------------------------------------------------------------------------
   !#define _CRT_SECURE_NO_DEPRECATE
   !
   !#include <math.h>
   !#include "headers.h"

   !-----------------------------------------------------------------------------
   !  Constants
   !-----------------------------------------------------------------------------
   !kind= 2
   !                                       ! @ 20 deg C (sq ft/sec)

   !-----------------------------------------------------------------------------
   !  External functions (declared in funcs.h)
   !-----------------------------------------------------------------------------
   ! forcemain_getEquivN
   ! forcemain_getRoughFactor
   ! forcemain_getFricSlope

   !-----------------------------------------------------------------------------
   !  Local functions
   !-----------------------------------------------------------------------------
   !static double forcemain_getFricFactor(double e, double hrad, double re)
   !static double forcemain_getReynolds(double v, double hrad)
CONTAINS ! Kinematic viscosity of water
   !=============================================================================

   FUNCTION forcemain_getequivn(J, K)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            REAL64
      !
      !  Input:   j = link index
      !           k = conduit index
      !  Output:  returns an equivalent Manning's n for a force main
      !  Purpose: computes a Mannng's n that results in the same normal flow
      !           value for a force main flowing full under fully turbulent
      !           conditions using either the Hazen-Williams or Dary-Weisbach
      !           flow equations.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: forcemain_getequivn
      INTEGER, INTENT(IN) :: J
      INTEGER(KIND=INT16), INTENT(IN) :: K
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: d, f, lval
      !
      ! End of declarations
      !

      !TXsect xsect = arrLink(j)%xsect
      d = ARrlink(J)%xsect%yfull
      SELECT CASE (FOrcemaineqn)
      CASE (H_W)
         forcemain_getequivn = REAL(1.067 / ARrlink(J)%xsect%rbot * ((d / COnduit(K)%SLOPE)**0.04), &
               KIND=KIND(forcemain_getequivn))
         RETURN
      CASE (D_W)
         lval = 1.0E12
         f = forcemain_getfricfactor(ARrlink(J)%xsect%rbot, d / 4.0, lval)
         forcemain_getequivn = REAL(sqrt(f / 185.0) * (d**(1.0 / 6.0)), KIND=KIND(&
               forcemain_getequivn))
         RETURN
      END SELECT
      forcemain_getequivn = REAL(COnduit(K)%roughness, KIND=KIND(forcemain_getequivn))
   END FUNCTION forcemain_getequivn


   !
   !=============================================================================

   FUNCTION forcemain_getroughfactor(J, Lengthfactor)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           lengthFactor = factor by which a pipe will be artifically lengthened
      !  Output:  returns a roughness adjustment factor for a force main
      !  Purpose: computes an adjustment factor for a force main that compensates for
      !           any artificial lengthening the pipe may have received.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: forcemain_getroughfactor
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Lengthfactor
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: r
      !
      ! End of declarations
      !
      !TXsect xsect = arrLink(j)%xsect
      SELECT CASE (FOrcemaineqn)
      CASE (H_W)
         r = 1.318 * ARrlink(J)%xsect%rbot * (Lengthfactor**0.54)
         forcemain_getroughfactor = REAL(GRAVITY / (r**1.852), KIND=KIND(forcemain_getroughfactor))
         RETURN
      CASE (D_W)
         forcemain_getroughfactor = REAL(1.0 / 8.0 / Lengthfactor, KIND=KIND(&
               forcemain_getroughfactor))
         RETURN
      END SELECT
      forcemain_getroughfactor = 0.0
   END FUNCTION forcemain_getroughfactor


   !
   !=============================================================================

   FUNCTION forcemain_getfricslope(J, V, Hrad)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           v = flow velocity (ft/sec)
      !           hrad = hydraulic radius (ft)
      !  Output:  returns a force main pipe's friction slope
      !  Purpose: computes the headloss per unit length used in dynamic wave
      !           flow routing for a pressurized force main using either the
      !           Hazen-Williams or Darcy-Weisbach flow equations.
      !  Note:    the pipe's roughness factor was saved in xsect.sBot in
      !           conduit_validate() in LINK.C.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: forcemain_getfricslope
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: V
      REAL(KIND=REAL64), INTENT(IN) :: Hrad
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: f, re
      !
      ! End of declarations
      !
      !type(TXsect) :: xsect = arrLink(j)%xsect
      SELECT CASE (FOrcemaineqn)
      CASE (H_W)
         forcemain_getfricslope = REAL( &
               & ARrlink(J)%xsect%sbot * (V**0.852) / (Hrad**1.1667), KIND=KIND(&
               forcemain_getfricslope))!(5.0.012 - LR)
         RETURN
      CASE (D_W)
         re = forcemain_getreynolds(V, Hrad)
         f = forcemain_getfricfactor(ARrlink(J)%xsect%rbot, Hrad, re)
         forcemain_getfricslope = REAL(f * ARrlink(J)%xsect%sbot * V / Hrad, KIND=KIND(&
               forcemain_getfricslope))
         RETURN
      END SELECT
      forcemain_getfricslope = 0.0
   END FUNCTION forcemain_getfricslope


   !
   !=============================================================================

   FUNCTION forcemain_getreynolds(V, Hrad)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   v = flow velocity (ft/sec)
      !           hrad = hydraulic radius (ft)
      !  Output:  returns a flow's Reynolds Number
      !  Purpose: computes a flow's Reynolds Number
      !
      !
      ! Function and Dummy argument declarations
      !
      REAL :: forcemain_getreynolds
      REAL(KIND=REAL64), INTENT(IN) :: V
      REAL(KIND=REAL64), INTENT(IN) :: Hrad
      !
      ! End of declarations
      !
      forcemain_getreynolds = REAL(4.0 * Hrad * V / VISCOS, KIND=KIND(forcemain_getreynolds))
   END FUNCTION forcemain_getreynolds


   !
   !=============================================================================

   RECURSIVE FUNCTION forcemain_getfricfactor(E, Hrad, Re) RESULT(f)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   e = roughness height (ft)
      !           hrad = hydraulic radius (ft)
      !           re = Reynolds number
      !  Output:  returns a Darcy-Weisbach friction factor
      !  Purpose: computes the Darcy-Weisbach friction factor for a force main
      !           using the Swamee and Jain approximation to the Colebrook-White
      !           equation.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: E
      REAL(KIND=REAL64), INTENT(IN) :: Hrad
      REAL(KIND=REAL64), INTENT(IN) :: Re
      !
      ! Local variable declarations
      !
      REAL :: f
      REAL(KIND=REAL64) :: mre
      !
      ! End of declarations
      !

      mre = Re
      IF (mre < 10.0) mre = 10.0
      IF (mre <= 2000.0) THEN
         f = REAL(64.0 / mre, KIND=KIND(f))
      ELSE IF (mre < 4000.0) THEN
         f = forcemain_getfricfactor(E, Hrad, 4000.0D00)
         f = REAL(0.032 + (f - 0.032) * (mre - 2000.0) / 2000.0, KIND=KIND(f))
      ELSE
         f = REAL(E / 3.7 / (4.0 * Hrad), KIND=KIND(f))
         IF (mre < 1.0E10) f = REAL(f + 5.74 / (mre**0.9), KIND=KIND(f))
         f = log10(f)
         f = 0.25 / f / f
      END IF
   END FUNCTION forcemain_getfricfactor
   !
END MODULE forcemain
