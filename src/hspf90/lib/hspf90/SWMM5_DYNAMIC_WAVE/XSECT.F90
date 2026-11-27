!
!!=============================================================================
MODULE modxsect
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   REAL(KIND=REAL64), PARAMETER :: RECT_ALFMAX = 0.97, RECT_TRIANG_ALFMAX = 0.98, &
         RECT_ROUND_ALFMAX = 0.98
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64), DIMENSION(25) :: amax = [1.0, 0.9756, 0.9756, 0.97, 1.0, 1.0, 1.0, 1.0, 1.0, &
         0.98, &
         0.98, 0.96, 0.96, 0.96, 0.92, 0.96, 0.96, 0.96, 0.98, 0.98, 0.96, 0.96, 1.0, 0.96, 0.9756]
   REAL(KIND=REAL64) :: qcritical, sstar
   TYPE(txsect) :: xstar
   !
   ! End of declarations
   !
   !-----------------------------------------------------------------------------
   !   xsect.c
   !
   !   Project:  EPA SWMM5
   !   Version:  5.0
   !   Date:     6/19/07   (Build 5.0.010)
   !             2/4/08    (Build 5.0.012)
   !             1/21/09   (Build 5.0.014)
   !             04/20/11  (Build 5.0.022)
   !   Author:   L. Rossman
   !
   !   Cross section geometry functions.
   !
   !   The primary functions are:
   !      getAofY   -- returns area given depth
   !      getWofY   -- returns top width given depth
   !      getRofY   -- returns hyd. radius given depth
   !      getYofA   -- returns flow depth given area
   !      getRofA   -- returns hyd. radius given area
   !      getSofA   -- returns section factor given area
   !      getAofS   -- returns area given section factor
   !      getdSdA   -- returns derivative of section factor w.r.t. area
   !   where
   !      Y = flow depth
   !      A = flow area
   !      R = hyd. radius
   !      S = section factor = A*R^(2/3)
   !-----------------------------------------------------------------------------

   !-----------------------------------------------------------------------------
   ! Constants
   !-----------------------------------------------------------------------------

   ! Ratio of area at max. flow to full area
   ! (= 1.0 for open shapes, < 1.0 for closed shapes)
   !kind= 1
   ! !  DUMMY
   ! !  CIRCULAR
   ! !  FILLED_CIRCULAR
   ! !  RECT_CLOSED
   ! !  RECT_OPEN
   ! !  TRAPEZOIDAL
   ! !  TRIANGULAR
   ! !  PARABOLIC
   ! !  POWERFUNC
   ! !  RECT_TRIANG
   ! !  RECT_ROUND
   ! !  MOD_BASKET
   ! !  HORIZ_ELLIPSE
   ! !  VERT_ELLIPSE
   ! !  ARCH
   ! !  EGGSHAPED
   ! !  HORSESHOE
   ! !  GOTHIC
   ! !  CATENARY
   ! !  SEMIELLIPTICAL
   ! !  BASKETHANDLE
   ! !  SEMICIRCULAR
   ! !  IRREGULAR
   ! !  CUSTOM                                       !(5.0.010 - LR)

   !-----------------------------------------------------------------------------
   !  Shared variables
   !-----------------------------------------------------------------------------
   !  FORCE_MAIN                                   !(5.0.010 - LR)
   ! section factor
   ! pointer to a cross section object

   !-----------------------------------------------------------------------------
   !  External functions (declared in funcs.h)
   !-----------------------------------------------------------------------------
   !  xsect_isOpen
   !  xsect_setParams
   !  xsect_setIrregXsectParams
   !  xsect_setCustomXsectParams                                                 !(5.0.010 - LR)
   !  xsect_getAmax
   !  xsect_getSofA
   !  xsect_getYofA
   !  xsect_getRofA
   !  xsect_getAofS
   !  xsect_getdSdA
   !  xsect_getAofY
   !  xsect_getRofY
   !  xsect_getWofY
   !  xsect_getYcrit

CONTAINS ! critical flow
   FUNCTION xsect_isopen(Xtype)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT8
      !
      !  Input:   type = type of xsection shape
      !  Output:  returns 1 if xsection is open, 0 if not
      !  Purpose: determines if a xsection type is open or closed.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      LOGICAL :: xsect_isopen
      INTEGER(KIND=INT8), INTENT(IN) :: Xtype
      !
      ! End of declarations
      !
      IF (AMax(Xtype) >= 1.0) THEN
         xsect_isopen = .TRUE.
      ELSE
         xsect_isopen = .FALSE.
      END IF
   END FUNCTION xsect_isopen


   !=============================================================================

   FUNCTION xsect_setparams(Xsect, Datatype, P, Aucf)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !           type = xsection shape type
      !           p() = vector or xsection parameters
      !           aUcf = units correction factor
      !  Output:  returns .true. if successful, .false. if not
      !  Purpose: assigns parameters to a cross section's data structure.
      !
      USE consts
      USE enums
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      LOGICAL :: xsect_setparams
      TYPE(txsect), INTENT(INOUT) :: Xsect
      INTEGER, INTENT(IN) :: Datatype
      REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(:) :: P
      REAL(KIND=REAL64), INTENT(IN) :: Aucf
      !
      ! Local variable declarations
      !
      INTEGER :: index
      REAL(KIND=REAL64) :: mamax, theta
      !
      ! End of declarations
      !

      IF (Datatype/=DUMMY .AND. P(1) <= 0.0) THEN
         xsect_setparams = .FALSE.
         RETURN
      END IF
      Xsect%Datatype = INT(Datatype, KIND=KIND(Xsect%Datatype))
      SELECT CASE (Xsect%Datatype)
      CASE (DUMMY)
         Xsect%yfull = P_TINY
         Xsect%wmax = P_TINY
         Xsect%afull = P_TINY
         Xsect%rfull = P_TINY
         Xsect%sfull = P_TINY
         Xsect%smax = P_TINY
         !break

      CASE (CIRCULAR)
         Xsect%yfull = P(1) / Aucf
         Xsect%wmax = Xsect%yfull
         Xsect%afull = PI / 4.0 * Xsect%yfull * Xsect%yfull
         Xsect%rfull = 0.2500 * Xsect%yfull
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = 1.08 * Xsect%sfull
         !break

      CASE (FORCE_MAIN) !(5.0.010 - LR)
         Xsect%yfull = P(1) / Aucf !(5.0.010 - LR)
         Xsect%wmax = Xsect%yfull !(5.0.010 - LR)
         Xsect%afull = PI / 4.0 * Xsect%yfull * Xsect%yfull !(5.0.010 - LR)
         Xsect%rfull = 0.2500 * Xsect%yfull !(5.0.010 - LR)
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(0.63)) !(5.0.010 - LR)
         Xsect%smax = 1.06949 * Xsect%sfull !(5.0.010 - LR)

         ! --- save C-factor or roughness in rBot position                     !(5.0.010 - LR)
         Xsect%rbot = P(2) !(5.0.010 - LR)
         !break                                                                 !(5.0.010 - LR)

      CASE (FILLED_CIRCULAR)
         IF (P(2) >= P(1)) THEN
            xsect_setparams = .FALSE.
            RETURN
         END IF

         ! --- initially compute full values for unfilled pipe
         Xsect%yfull = P(1) / Aucf
         Xsect%wmax = Xsect%yfull
         Xsect%afull = PI / 4.0 * Xsect%yfull * Xsect%yfull
         Xsect%rfull = 0.2500 * Xsect%yfull

         ! --- find:
         !     yBot = depth of filled bottom
         !     aBot = area of filled bottom
         !     sBot = width of filled bottom
         !     rBot = wetted perimeter of filled bottom
         Xsect%ybot = P(2) / Aucf
         Xsect%abot = circ_getaofy(Xsect, Xsect%ybot)
         Xsect%sbot = xsect_getwofy(Xsect, Xsect%ybot)
         Xsect%rbot = Xsect%abot &
               / (Xsect%rfull * lookup(Xsect%ybot / Xsect%yfull, XS_R_CIRC, N_R_CIRC))

         ! --- revise full values for filled bottom
         Xsect%afull = Xsect%afull - Xsect%abot
         Xsect%rfull = Xsect%afull / (PI * Xsect%yfull - Xsect%rbot + Xsect%sbot)
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = 1.08 * Xsect%sfull
         Xsect%yfull = Xsect%yfull - Xsect%ybot
         !break

      CASE (EGGSHAPED)
         Xsect%yfull = P(1) / Aucf
         Xsect%afull = 0.5105 * Xsect%yfull * Xsect%yfull
         Xsect%rfull = 0.1931 * Xsect%yfull
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = 1.065 * Xsect%sfull
         Xsect%wmax = 2.0 / 3.0 * Xsect%yfull
         !break

      CASE (HORSESHOE)
         Xsect%yfull = P(1) / Aucf
         Xsect%afull = 0.8293 * Xsect%yfull * Xsect%yfull
         Xsect%rfull = 0.2538 * Xsect%yfull
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = 1.077 * Xsect%sfull
         Xsect%wmax = 1.0 * Xsect%yfull
         !break

      CASE (GOTHIC)
         Xsect%yfull = P(1) / Aucf
         Xsect%afull = 0.6554 * Xsect%yfull * Xsect%yfull
         Xsect%rfull = 0.2269 * Xsect%yfull
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = 1.065 * Xsect%sfull
         Xsect%wmax = 0.84 * Xsect%yfull
         !break

      CASE (CATENARY)
         Xsect%yfull = P(1) / Aucf
         Xsect%afull = 0.70277 * Xsect%yfull * Xsect%yfull
         Xsect%rfull = 0.23172 * Xsect%yfull
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = 1.05 * Xsect%sfull
         Xsect%wmax = 0.9 * Xsect%yfull
         !break

      CASE (SEMIELLIPTICAL)
         Xsect%yfull = P(1) / Aucf
         Xsect%afull = 0.785 * Xsect%yfull * Xsect%yfull
         Xsect%rfull = 0.242 * Xsect%yfull
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = 1.045 * Xsect%sfull
         Xsect%wmax = 1.0 * Xsect%yfull
         !break

      CASE (BASKETHANDLE)
         Xsect%yfull = P(1) / Aucf
         Xsect%afull = 0.7862 * Xsect%yfull * Xsect%yfull
         Xsect%rfull = 0.2464 * Xsect%yfull
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = 1.06078 * Xsect%sfull
         Xsect%wmax = 0.944 * Xsect%yfull
         !break

      CASE (SEMICIRCULAR)
         Xsect%yfull = P(1) / Aucf
         Xsect%afull = 1.2697 * Xsect%yfull * Xsect%yfull
         Xsect%rfull = 0.2946 * Xsect%yfull
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = 1.06637 * Xsect%sfull
         Xsect%wmax = 1.64 * Xsect%yfull
         !break

      CASE (RECT_CLOSED)
         IF (P(2) <= 0.0) THEN
            xsect_setparams = .FALSE.
            RETURN
         END IF
         Xsect%yfull = P(1) / Aucf
         Xsect%wmax = P(2) / Aucf
         Xsect%afull = Xsect%yfull * Xsect%wmax
         Xsect%rfull = Xsect%afull / (2.0 * (Xsect%yfull + Xsect%wmax))
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         mamax = RECT_ALFMAX * Xsect%afull
         Xsect%smax = mamax * (rect_closed_getrofa(Xsect, mamax)**(2.0 / 3.0))
         !break

      CASE (RECT_OPEN)
         IF (P(2) <= 0.0) THEN
            xsect_setparams = .FALSE.
            RETURN
         END IF
         Xsect%yfull = P(1) / Aucf
         Xsect%wmax = P(2) / Aucf
         Xsect%afull = Xsect%yfull * Xsect%wmax
         Xsect%rfull = Xsect%afull / (2.0 * Xsect%yfull + Xsect%wmax)
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = Xsect%sfull
         !break

      CASE (RECT_TRIANG)
         IF (P(2) <= 0.0 .OR. P(3) <= 0.0) THEN
            xsect_setparams = .FALSE.
            RETURN
         END IF
         Xsect%yfull = P(1) / Aucf
         Xsect%wmax = P(2) / Aucf
         Xsect%ybot = P(3) / Aucf

         ! --- area of bottom triangle
         Xsect%abot = Xsect%ybot * Xsect%wmax / 2.0

         ! --- slope of bottom side wall
         Xsect%sbot = Xsect%wmax / Xsect%ybot / 2.0

         ! --- length of side wall per unit of depth
         Xsect%rbot = sqrt(1.0 + Xsect%sbot * Xsect%sbot)

         Xsect%afull = Xsect%wmax * (Xsect%yfull - Xsect%ybot / 2.0)
         Xsect%rfull = Xsect%afull &
               / (2.0 * Xsect%ybot * Xsect%rbot + 2.0 * (Xsect%yfull - Xsect%ybot) &
               & + Xsect%wmax)
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         mamax = RECT_TRIANG_ALFMAX * Xsect%afull
         Xsect%smax = mamax * (rect_triang_getrofa(Xsect, mamax)**(2.0 / 3.0))
         !break

      CASE (RECT_ROUND)
         IF (P(2) <= 0.0) THEN
            xsect_setparams = .FALSE. !(5.0.014 -LR)
            RETURN
         END IF
         IF (P(3) < P(2) / 2.0) P(3) = P(2) / 2.0 !(5.0.014 - LR)
         Xsect%yfull = P(1) / Aucf
         Xsect%wmax = P(2) / Aucf
         Xsect%rbot = P(3) / Aucf

         ! --- angle of circular arc
         theta = 2.0 * asin(Xsect%wmax / 2.0 / Xsect%rbot)

         ! --- area of circular bottom
         Xsect%abot = Xsect%rbot * Xsect%rbot / 2.0 * (theta - sin(theta))

         ! --- section factor for circular bottom
         Xsect%sbot = PI * Xsect%rbot * Xsect%rbot * ((Xsect%rbot / 2.0)**(2.0 / 3.0))

         ! --- depth of circular bottom
         Xsect%ybot = Xsect%rbot * (1.0 - cos(theta / 2.0))

         Xsect%afull = Xsect%wmax * (Xsect%yfull - Xsect%ybot) + Xsect%abot
         Xsect%rfull = Xsect%afull &
               / (Xsect%rbot * theta + 2.0 * (Xsect%yfull - Xsect%ybot) + Xsect%wmax)
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         mamax = RECT_ROUND_ALFMAX * Xsect%afull
         Xsect%smax = mamax * (rect_round_getrofa(Xsect, mamax)**(2.0 / 3.0))
         !break

      CASE (MOD_BASKET)

         !! --- The code below was modified to accommodate a more                     !(5.0.014 -
         !! LR)
         !!     general type of modified baskethandle cross-section.

         IF (P(2) <= 0.0) THEN
            xsect_setparams = .FALSE.
            RETURN
         END IF
         IF (P(3) < P(2) / 2.0) P(3) = P(2) / 2.0
         Xsect%yfull = P(1) / Aucf
         Xsect%wmax = P(2) / Aucf

         ! --- radius of circular arc
         Xsect%rbot = P(3) / Aucf

         ! --- angle of circular arc
         theta = 2.0 * asin(Xsect%wmax / 2.0 / Xsect%rbot)
         Xsect%sbot = theta

         ! --- height of circular arc
         Xsect%ybot = Xsect%rbot * (1.0 - cos(theta / 2.0))

         ! --- area of circular arc
         Xsect%abot = Xsect%rbot * Xsect%rbot / 2.0 * (theta - sin(theta))

         ! --- full area
         Xsect%afull = (Xsect%yfull - Xsect%ybot) * Xsect%wmax + Xsect%abot

         ! --- full hydraulic radius & section factor
         Xsect%rfull = Xsect%afull &
               / (Xsect%rbot * theta + 2.0 * (Xsect%yfull - Xsect%ybot) + Xsect%wmax)
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))

         ! --- area corresponding to max. section factor
         Xsect%smax = xsect_getsofa(Xsect, AMax(MOD_BASKET) * Xsect%afull)
         !break

      CASE (TRAPEZOIDAL)
         IF (P(2) < 0.0 .OR. P(3) < 0.0 .OR. P(4) < 0.0) THEN
            xsect_setparams = .FALSE.
            RETURN
         END IF
         Xsect%yfull = P(1) / Aucf

         ! --- bottom width
         Xsect%ybot = P(2) / Aucf

         ! --- avg. slope of side walls
         Xsect%sbot = (P(3) + P(4)) / 2.0

         ! --- length of side walls per unit of depth
         Xsect%rbot = sqrt(1.0 + P(3) * P(3)) + sqrt(1.0 + P(4) * P(4))

         ! --- top width
         Xsect%wmax = Xsect%ybot + Xsect%yfull * (P(3) + P(4))

         Xsect%afull = (Xsect%ybot + Xsect%sbot * Xsect%yfull) * Xsect%yfull
         Xsect%rfull = Xsect%afull / (Xsect%ybot + Xsect%yfull * Xsect%rbot)
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = Xsect%sfull
         !break

      CASE (TRIANGULAR)
         IF (P(2) <= 0.0) THEN
            xsect_setparams = .FALSE.
            RETURN
         END IF
         Xsect%yfull = P(1) / Aucf
         Xsect%wmax = P(2) / Aucf

         ! --- slope of side walls
         Xsect%sbot = Xsect%wmax / Xsect%yfull / 2.0

         ! --- length of side wall per unit of depth
         Xsect%rbot = sqrt(1.0 + Xsect%sbot * Xsect%sbot)

         Xsect%afull = Xsect%yfull * Xsect%yfull * Xsect%sbot
         Xsect%rfull = Xsect%afull / (2.0 * Xsect%yfull * Xsect%rbot)
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = Xsect%sfull
         !break

      CASE (PARABOLIC)
         IF (P(2) <= 0.0) THEN
            xsect_setparams = .FALSE.
            RETURN
         END IF
         Xsect%yfull = P(1) / Aucf
         Xsect%wmax = P(2) / Aucf

         ! --- rBot :: 1/c^.5, where y = c*x^2 is eqn. of parabolic shape
         Xsect%rbot = Xsect%wmax / 2.0 / sqrt(Xsect%yfull)

         Xsect%afull = (2.0 / 3.0) * Xsect%yfull * Xsect%wmax
         Xsect%rfull = xsect_getrofy(Xsect, Xsect%yfull)
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = Xsect%sfull
         !break

      CASE (POWERFUNC)
         IF (P(2) <= 0.0 .OR. P(3) <= 0.0) THEN
            xsect_setparams = .FALSE.
            RETURN
         END IF
         Xsect%yfull = P(1) / Aucf
         Xsect%wmax = P(2) / Aucf
         Xsect%sbot = 1.0 / P(3)
         Xsect%rbot = Xsect%wmax / (Xsect%sbot + 1) / (Xsect%yfull**Xsect%sbot)
         Xsect%afull = Xsect%yfull * Xsect%wmax / (Xsect%sbot + 1)
         Xsect%rfull = xsect_getrofy(Xsect, Xsect%yfull)
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = Xsect%sfull
         !break

      CASE (HORIZ_ELLIPSE)
         IF (abs(P(2) - 0.0) < P_TINY) THEN ! std. ellipse pipe
            index = int(floor(P(1))) - 1 ! size code
            IF (index < 0 .OR. index >= NUMCODESELLIPSE) THEN
               xsect_setparams = .FALSE.
               RETURN
            END IF
            Xsect%yfull = XS_MINORAXIS_ELLIPSE(index) / 12.0
            Xsect%wmax = XS_MAJORAXIS_ELLIPSE(index) / 12.0
            Xsect%afull = XS_AFULL_ELLIPSE(index)
            Xsect%rfull = XS_RFULL_ELLIPSE(index)
         ELSE
            ! --- length of minor axis
            Xsect%yfull = P(1) / Aucf

            ! --- length of major axis
            IF (P(2) < 0.0) THEN
               xsect_setparams = .FALSE.
               RETURN
            END IF
            Xsect%wmax = P(2) / Aucf
            Xsect%afull = 1.2692 * Xsect%yfull * Xsect%yfull
            Xsect%rfull = 0.3061 * Xsect%yfull
         END IF
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = Xsect%sfull
         !break

      CASE (VERT_ELLIPSE)
         IF (abs(P(2) - 0.0) < P_TINY) THEN ! std. ellipse pipe
            index = int(floor(P(1))) - 1 ! size code
            IF (index < 0 .OR. index >= NUMCODESELLIPSE) THEN
               xsect_setparams = .FALSE.
               RETURN
            END IF
            Xsect%yfull = XS_MAJORAXIS_ELLIPSE(index) / 12.0
            Xsect%wmax = XS_MINORAXIS_ELLIPSE(index) / 12.0
            Xsect%afull = XS_AFULL_ELLIPSE(index)
            Xsect%rfull = XS_RFULL_ELLIPSE(index)
         ELSE
            ! --- length of major axis
            IF (P(2) < 0.0) THEN
               xsect_setparams = .FALSE.
               RETURN
            END IF

            ! --- length of minor axis
            Xsect%yfull = P(1) / Aucf
            Xsect%wmax = P(2) / Aucf
            Xsect%afull = 1.2692 * Xsect%wmax * Xsect%wmax
            Xsect%rfull = 0.3061 * Xsect%wmax
         END IF
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = Xsect%sfull
         !break

      CASE (ARCH)
         IF (abs(P(2) - 0.0) < P_TINY) THEN ! std. arch pipe
            index = int(floor(P(1))) - 1 ! size code
            IF (index < 0 .OR. index >= NUMCODESARCH) THEN
               xsect_setparams = .FALSE.
               RETURN
            END IF
            Xsect%yfull = XS_YFULL_ARCH(index) / 12.0 ! Yfull units are inches
            Xsect%wmax = XS_WMAX_ARCH(index) / 12.0 ! Wmax units are inches
            Xsect%afull = XS_AFULL_ARCH(index)
            Xsect%rfull = XS_RFULL_ARCH(index)
         ELSE ! non-std. arch pipe
            IF (P(2) < 0.0) THEN
               xsect_setparams = .FALSE.
               RETURN
            END IF
            Xsect%yfull = P(1) / Aucf
            Xsect%wmax = P(2) / Aucf
            Xsect%afull = 0.7879 * Xsect%yfull * Xsect%wmax
            Xsect%rfull = 0.2991 * Xsect%yfull
         END IF
         Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
         Xsect%smax = Xsect%sfull
         !break
      END SELECT

      xsect_setparams = .TRUE.
   END FUNCTION xsect_setparams


   !
   !=============================================================================

   SUBROUTINE xsect_setirregxsectparams(Xsect)
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !  Output:  none
      !  Purpose: assigns transect parameters to an irregular shaped cross section.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      TYPE(txsect), INTENT(INOUT) :: Xsect
      !
      ! Local variable declarations
      !
      INTEGER :: index
      !
      ! End of declarations
      !
      index = Xsect%TRansect
      Xsect%yfull = TRansect(index)%yfull
      Xsect%wmax = TRansect(index)%wmax
      Xsect%afull = TRansect(index)%afull
      Xsect%rfull = TRansect(index)%rfull
      Xsect%sfull = Xsect%afull * (Xsect%rfull**(2.0 / 3.0))
      Xsect%smax = TRansect(index)%smax
      Xsect%abot = TRansect(index)%AMax
   END SUBROUTINE xsect_setirregxsectparams


   !=============================================================================
   !
   SUBROUTINE xsect_setcustomxsectparams(Xsect) !(5.0.010 - LR)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !                                                                             !(5.0.010 - LR)
      !  Input:   xsect = ptr. to a cross section data structure                    !(5.0.010 - LR)
      !  Output:  none                                                              !(5.0.010 - LR)
      !  Purpose: assigns parameters to a custom-shaped cross section.              !(5.0.010 - LR)
      !                                                                             !(5.0.010 - LR)
      USE headers
      !
      ! Dummy argument declarations
      !
      TYPE(txsect), INTENT(INOUT) :: Xsect
      !
      ! Local variable declarations
      !
      INTEGER :: index
      REAL(KIND=REAL64) :: yfull
      !
      ! End of declarations
      !
      !(5.0.010 - LR)
      !(5.0.010 - LR)
      !(5.0.010 - LR)
      index = CUrve(Xsect%TRansect)%refersto !(5.0.010 - LR)
      yfull = Xsect%yfull !(5.0.010 - LR)
      Xsect%wmax = SHape(index)%wmax * yfull !(5.0.010 - LR)
      Xsect%afull = SHape(index)%afull * yfull * yfull !(5.0.010 - LR)
      Xsect%rfull = SHape(index)%rfull * yfull !(5.0.010 - LR)
      Xsect%sfull = Xsect%afull * ((Xsect%rfull)**(2.0 / 3.0)) !(5.0.010 - LR)
      Xsect%smax = SHape(index)%smax * yfull * yfull * (yfull**(2.0 / 3.0)) !(5.0.010 - LR)
      Xsect%abot = SHape(index)%AMax * yfull * yfull !(5.0.010 - LR)
   END SUBROUTINE xsect_setcustomxsectparams !(5.0.010 - LR)


   !
   !!=============================================================================
   !
   FUNCTION xsect_getamax(Xsect)
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !  Output:  returns area (ft2)
      !  Purpose: finds xsection area at maximum flow depth.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: xsect_getamax
      TYPE(txsect), INTENT(INOUT) :: Xsect
      !
      ! End of declarations
      !
      !/*
      !    if ( xsect%type == MOD_BASKET )
      !    {
      !        return xsect%yBot*xsect%wMax +
      !            PI / 4.0 * xsect%wMax * xsect%wMax * (0.96-0.5)
      !    }
      !    else
      !*/
      IF (Xsect%datatype == IRREGULAR) THEN
         xsect_getamax = REAL(Xsect%abot, KIND=KIND(xsect_getamax))
      ELSE IF (Xsect%datatype == CUSTOM) THEN
         xsect_getamax = REAL(Xsect%abot, KIND=KIND(xsect_getamax))!(5.0.010 - LR)
      ELSE
         xsect_getamax = REAL(AMax(Xsect%datatype) * Xsect%afull, KIND=KIND(xsect_getamax))
      END IF
   END FUNCTION xsect_getamax


   !
   !=============================================================================

   FUNCTION xsect_getsofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input   xsect = ptr. to a cross section data structure
      !           a = area (ft2)
      !  Output  returns section factor (ft^(8/3))
      !  Purpose computes xsection's section factor at a given area.
      !
      USE enums
      USE consts
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: xsect_getsofa
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alpha, r
      !
      ! End of declarations
      !

      !    real(kind=dp) :: xsect_getRofA
      !    real(kind=dp) :: rect_triang_getSofA, rect_round_getSofA, rect_open_getSofA,
      ! rect_closed_getSofA
      !

      alpha = A / Xsect%afull

      SELECT CASE (Xsect%datatype)
      CASE (FORCE_MAIN, CIRCULAR) !(5.0.01 - LR)
         xsect_getsofa = circ_getsofa(Xsect, A)
         RETURN

      CASE (EGGSHAPED)
         xsect_getsofa = REAL(Xsect%sfull * lookup(alpha, XS_S_EGG, N_S_EGG), KIND=KIND(&
               xsect_getsofa))
         RETURN

      CASE (HORSESHOE)
         xsect_getsofa = REAL(Xsect%sfull * lookup(alpha, XS_S_HORSESHOE, N_S_HORSESHOE), KIND=KIND&
               (xsect_getsofa))
         RETURN

      CASE (GOTHIC)
         xsect_getsofa = REAL(Xsect%sfull * lookup(alpha, XS_S_GOTHIC, N_S_GOTHIC), KIND=KIND(&
               xsect_getsofa))
         RETURN

      CASE (CATENARY)
         xsect_getsofa = REAL(Xsect%sfull * lookup(alpha, XS_S_CATENARY, N_S_CATENARY), KIND=KIND(&
               xsect_getsofa))
         RETURN

      CASE (SEMIELLIPTICAL)
         xsect_getsofa = REAL(Xsect%sfull * lookup(alpha, XS_S_SEMIELLIP, N_S_SEMIELLIP), KIND=KIND&
               (xsect_getsofa))
         RETURN

      CASE (BASKETHANDLE)
         xsect_getsofa = REAL(Xsect%sfull * lookup(alpha, XS_S_BASKETHANDLE, N_S_BASKETHANDLE), &
               KIND=KIND(xsect_getsofa))
         RETURN

      CASE (SEMICIRCULAR)
         xsect_getsofa = REAL(Xsect%sfull * lookup(alpha, XS_S_SEMICIRC, N_S_SEMICIRC), KIND=KIND(&
               xsect_getsofa))
         RETURN

      CASE (RECT_CLOSED)
         xsect_getsofa = rect_closed_getsofa(Xsect, A)
         RETURN

      CASE (RECT_OPEN)
         xsect_getsofa = rect_open_getsofa(Xsect, A)
         RETURN

      CASE (RECT_TRIANG)
         xsect_getsofa = rect_triang_getsofa(Xsect, A)
         RETURN

      CASE (RECT_ROUND)
         xsect_getsofa = rect_round_getsofa(Xsect, A)
         RETURN

      CASE DEFAULT
         IF (abs(A - 0.0) < P_TINY) THEN
            xsect_getsofa = 0.0
            RETURN
         END IF

         r = xsect_getrofa(Xsect, A)
         IF (r < P_TINY) THEN
            xsect_getsofa = 0.0
            RETURN
         END IF

         xsect_getsofa = REAL(A * (r**(2.0 / 3.0)), KIND=KIND(xsect_getsofa))
      END SELECT
   END FUNCTION xsect_getsofa


   !
   !=============================================================================

   FUNCTION xsect_getyofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input)   xsect = ptr. to a cross section data structure
      !           a = area (ft2)
      !  Output)  returns depth (ft)
      !  Purpose) computes xsection's depth at a given area.
      !
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL(KIND=REAL64) :: xsect_getyofa
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alpha, lval
      !
      ! End of declarations
      !
      alpha = A / Xsect%afull

      SELECT CASE (Xsect%datatype)
      CASE (FORCE_MAIN, CIRCULAR) !(5.0.010 - LR)
         lval = circ_getyofa(Xsect, A)

      CASE (FILLED_CIRCULAR)
         lval = filled_circ_getyofa(Xsect, A)

      CASE (EGGSHAPED)
         lval = Xsect%yfull * lookup(alpha, XS_Y_EGG, N_Y_EGG)

      CASE (HORSESHOE)
         lval = Xsect%yfull * lookup(alpha, XS_Y_HORSESHOE, N_Y_HORSESHOE)

      CASE (GOTHIC)
         lval = Xsect%yfull * lookup(alpha, XS_Y_GOTHIC, N_Y_GOTHIC)

      CASE (CATENARY)
         lval = Xsect%yfull * lookup(alpha, XS_Y_CATENARY, N_Y_CATENARY)

      CASE (SEMIELLIPTICAL)
         lval = Xsect%yfull * lookup(alpha, XS_Y_SEMIELLIP, N_Y_SEMIELLIP)

      CASE (BASKETHANDLE)
         lval = Xsect%yfull * lookup(alpha, XS_Y_BASKETHANDLE, N_Y_BASKETHANDLE)

      CASE (SEMICIRCULAR)
         lval = Xsect%yfull * lookup(alpha, XS_Y_SEMICIRC, N_Y_SEMICIRC)

      CASE (HORIZ_ELLIPSE)
         lval = Xsect%yfull * invlookup(alpha, XS_A_HORIZELLIPSE, N_A_HORIZELLIPSE)

      CASE (VERT_ELLIPSE)
         lval = Xsect%yfull * invlookup(alpha, XS_A_VERTELLIPSE, N_A_VERTELLIPSE)

      CASE (IRREGULAR)
         lval = Xsect%yfull * invlookup(alpha, TRansect(Xsect%TRansect)%areatbl, N_TRANSECT_TBL)

      CASE (CUSTOM) !(5.0.010 - LR)
         ! !(5.0.010 - LR)
         lval = Xsect%yfull * invlookup(alpha, SHape(CUrve(Xsect%TRansect)%refersto)%areatbl, &
               & N_SHAPE_TBL) !(5.0.010 - LR)

      CASE (ARCH)
         lval = Xsect%yfull * invlookup(alpha, XS_A_ARCH, N_A_ARCH)

      CASE (RECT_CLOSED)
         lval = A / Xsect%wmax

      CASE (RECT_TRIANG)
         lval = rect_triang_getyofa(Xsect, A)

      CASE (RECT_ROUND)
         lval = rect_round_getyofa(Xsect, A)

      CASE (RECT_OPEN)
         lval = A / Xsect%wmax

      CASE (MOD_BASKET)
         lval = mod_basket_getyofa(Xsect, A)

      CASE (TRAPEZOIDAL)
         lval = trapez_getyofa(Xsect, A)

      CASE (TRIANGULAR)
         lval = triang_getyofa(Xsect, A)

      CASE (PARABOLIC)
         lval = parab_getyofa(Xsect, A)

      CASE (POWERFUNC)
         lval = powerfunc_getyofa(Xsect, A)

      CASE DEFAULT
         lval = 0.0
      END SELECT

      xsect_getyofa = lval
   END FUNCTION xsect_getyofa


   !
   !!=============================================================================
   !
   FUNCTION xsect_getaofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !           y = depth (ft)
      !  Output:  returns area (ft2)
      !  Purpose: computes xsection's area at a given depth.
      !
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL(KIND=REAL64) :: xsect_getaofy
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: val, ynorm
      !
      ! End of declarations
      !
      !    real(kind=dp) :: powerfunc_getAofY, parab_getAofY, triang_getAofY
      !    real(kind=dp) :: mod_basket_getAofY, rect_round_getAofY, rect_triang_getAofY,
      ! filled_circ_getAofY
      ynorm = Y / Xsect%yfull

      IF (Y <= 0.0) THEN
         xsect_getaofy = 0.0
         RETURN
      END IF
      SELECT CASE (Xsect%datatype)
      CASE (FORCE_MAIN, CIRCULAR) !(5.0.010 - LR)
         val = Xsect%afull * lookup(ynorm, XS_A_CIRC, N_A_CIRC)
      CASE (FILLED_CIRCULAR)
         val = filled_circ_getaofy(Xsect, Y)
      CASE (EGGSHAPED)
         val = Xsect%afull * lookup(ynorm, XS_A_EGG, N_A_EGG)
      CASE (HORSESHOE)
         val = Xsect%afull * lookup(ynorm, XS_A_HORSESHOE, N_A_HORSESHOE)
      CASE (GOTHIC)
         val = Xsect%afull * invlookup(ynorm, XS_Y_GOTHIC, N_Y_GOTHIC)
      CASE (CATENARY)
         val = Xsect%afull * invlookup(ynorm, XS_Y_CATENARY, N_Y_CATENARY)
      CASE (SEMIELLIPTICAL)
         val = Xsect%afull * invlookup(ynorm, XS_Y_SEMIELLIP, N_Y_SEMIELLIP)
      CASE (BASKETHANDLE)
         val = Xsect%afull * lookup(ynorm, XS_A_BASKETHANDLE, N_A_BASKETHANDLE)
      CASE (SEMICIRCULAR)
         val = Xsect%afull * invlookup(ynorm, XS_Y_SEMICIRC, N_Y_SEMICIRC)
      CASE (HORIZ_ELLIPSE)
         val = Xsect%afull * lookup(ynorm, XS_A_HORIZELLIPSE, N_A_HORIZELLIPSE)
      CASE (VERT_ELLIPSE)
         val = Xsect%afull * lookup(ynorm, XS_A_VERTELLIPSE, N_A_VERTELLIPSE)
      CASE (ARCH)
         val = Xsect%afull * lookup(ynorm, XS_A_ARCH, N_A_ARCH)
      CASE (IRREGULAR)
         val = Xsect%afull * lookup(ynorm, TRansect(Xsect%TRansect)%areatbl, N_TRANSECT_TBL)
      CASE (CUSTOM) !(5.0.010 - LR)
         val = Xsect%afull * lookup(ynorm, SHape(CUrve(Xsect%TRansect)%refersto)%areatbl, &
               & N_SHAPE_TBL) !(5.0.010 - LR)
      CASE (RECT_CLOSED)
         val = Y * Xsect%wmax
      CASE (RECT_TRIANG)
         val = rect_triang_getaofy(Xsect, Y)
      CASE (RECT_ROUND)
         val = rect_round_getaofy(Xsect, Y)
      CASE (RECT_OPEN)
         val = Y * Xsect%wmax
      CASE (MOD_BASKET)
         val = mod_basket_getaofy(Xsect, Y)
      CASE (TRAPEZOIDAL)
         val = trapez_getaofy(Xsect, Y)
      CASE (TRIANGULAR)
         val = triang_getaofy(Xsect, Y)
      CASE (PARABOLIC)
         val = parab_getaofy(Xsect, Y)
      CASE (POWERFUNC)
         val = powerfunc_getaofy(Xsect, Y)
      CASE DEFAULT
         val = 0.0
      END SELECT
      xsect_getaofy = val
   END FUNCTION xsect_getaofy


   !
   !!=============================================================================
   !
   FUNCTION xsect_getwofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !           y = depth ft)
      !  Output:  returns top width (ft)
      !  Purpose: computes xsection's top width at a given depth.
      !

      USE enums
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: xsect_getwofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: val, ynorm
      !
      ! End of declarations
      !
      ynorm = Y / Xsect%yfull

      SELECT CASE (Xsect%datatype)
      CASE (FORCE_MAIN, CIRCULAR) !(5.0.010 - LR)
         val = Xsect%wmax * lookup(ynorm, XS_W_CIRC, N_W_CIRC)
      CASE (FILLED_CIRCULAR)
         ynorm = (Y + Xsect%ybot) / (Xsect%yfull + Xsect%ybot)
         val = Xsect%wmax * lookup(ynorm, XS_W_CIRC, N_W_CIRC)
      CASE (EGGSHAPED)
         val = Xsect%wmax * lookup(ynorm, XS_W_EGG, N_W_EGG)
      CASE (HORSESHOE)
         val = Xsect%wmax * lookup(ynorm, XS_W_HORSESHOE, N_W_HORSESHOE)
      CASE (GOTHIC)
         val = Xsect%wmax * lookup(ynorm, XS_W_GOTHIC, N_W_GOTHIC)
      CASE (CATENARY)
         val = Xsect%wmax * lookup(ynorm, XS_W_CATENARY, N_W_CATENARY)
      CASE (SEMIELLIPTICAL)
         val = Xsect%wmax * lookup(ynorm, XS_W_SEMIELLIP, N_W_SEMIELLIP)
      CASE (BASKETHANDLE)
         val = Xsect%wmax * lookup(ynorm, XS_W_BASKETHANDLE, N_W_BASKETHANDLE)
      CASE (SEMICIRCULAR)
         val = Xsect%wmax * lookup(ynorm, XS_W_SEMICIRC, N_W_SEMICIRC)
      CASE (HORIZ_ELLIPSE)
         val = Xsect%wmax * lookup(ynorm, XS_W_HORIZELLIPSE, N_W_HORIZELLIPSE)
      CASE (VERT_ELLIPSE)
         val = Xsect%wmax * lookup(ynorm, XS_W_VERTELLIPSE, N_W_VERTELLIPSE)
      CASE (ARCH)
         val = Xsect%wmax * lookup(ynorm, XS_W_ARCH, N_W_ARCH)
      CASE (IRREGULAR)
         val = Xsect%wmax * lookup(ynorm, TRansect(Xsect%TRansect)%widthtbl, N_TRANSECT_TBL)
      CASE (CUSTOM) !(5.0.010 - LR)
         ! !(5.0.010 - LR)
         val = Xsect%wmax * lookup(ynorm, SHape(CUrve(Xsect%TRansect)%refersto)%widthtbl, &
               & N_SHAPE_TBL) !(5.0.010 - LR)
      CASE (RECT_CLOSED)
         val = Xsect%wmax
      CASE (RECT_TRIANG)
         val = rect_triang_getwofy(Xsect, Y)
      CASE (RECT_ROUND)
         val = rect_round_getwofy(Xsect, Y)
      CASE (RECT_OPEN)
         val = Xsect%wmax
      CASE (MOD_BASKET)
         val = mod_basket_getwofy(Xsect, Y)
      CASE (TRAPEZOIDAL)
         val = trapez_getwofy(Xsect, Y)
      CASE (TRIANGULAR)
         val = triang_getwofy(Xsect, Y)
      CASE (PARABOLIC)
         val = parab_getwofy(Xsect, Y)
      CASE (POWERFUNC)
         val = powerfunc_getwofy(Xsect, Y)
      CASE DEFAULT
         val = 0.0
      END SELECT
      xsect_getwofy = REAL(val, KIND=KIND(xsect_getwofy))
   END FUNCTION xsect_getwofy


   !
   !!=============================================================================
   !
   FUNCTION xsect_getrofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !           y = depth (ft)
      !  Output:  returns hydraulic radius (ft)
      !  Purpose: computes xsection's hydraulic radius at a given depth.
      !
      USE consts
      USE enums
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: xsect_getrofy
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: lval, ynorm
      !
      ! End of declarations
      !

      ynorm = Y / Xsect%yfull

      SELECT CASE (Xsect%datatype)
      CASE (FORCE_MAIN, CIRCULAR)
         lval = Xsect%rfull * lookup(ynorm, XS_R_CIRC, N_R_CIRC) !(5.0.010 - LR)
      CASE (FILLED_CIRCULAR)
         IF (abs(Xsect%ybot - 0.0) < P_TINY) THEN !(5.0.022 - LR)
            lval = Xsect%rfull * lookup(ynorm, XS_R_CIRC, N_R_CIRC) !(5.0.022 - LR)
         ELSE
            lval = filled_circ_getrofy(Xsect, Y)
         END IF
      CASE (EGGSHAPED)
         lval = Xsect%rfull * lookup(ynorm, XS_R_EGG, N_R_EGG)
      CASE (HORSESHOE)
         lval = Xsect%rfull * lookup(ynorm, XS_R_HORSESHOE, N_R_HORSESHOE)
         RETURN
      CASE (BASKETHANDLE)
         lval = Xsect%rfull * lookup(ynorm, XS_R_BASKETHANDLE, N_R_BASKETHANDLE)
      CASE (HORIZ_ELLIPSE)
         xsect_getrofy = REAL(Xsect%rfull * lookup(ynorm, XS_R_HORIZELLIPSE, N_R_HORIZELLIPSE), &
               KIND=KIND(xsect_getrofy))
      CASE (VERT_ELLIPSE)
         lval = Xsect%rfull * lookup(ynorm, XS_R_VERTELLIPSE, N_R_VERTELLIPSE)
      CASE (ARCH)
         lval = Xsect%rfull * lookup(ynorm, XS_R_ARCH, N_R_ARCH)
      CASE (IRREGULAR)
         lval = Xsect%rfull * lookup(ynorm, TRansect(Xsect%TRansect)%hradtbl, N_TRANSECT_TBL)
      CASE (CUSTOM) !(5.0.010 - LR)
         lval = Xsect%rfull * lookup(ynorm, SHape(CUrve(Xsect%TRansect)%refersto)%hradtbl, &
               & N_SHAPE_TBL)
      CASE (RECT_TRIANG)
         lval = rect_triang_getrofy(Xsect, Y)
      CASE (RECT_ROUND)
         lval = rect_round_getrofy(Xsect, Y)
      CASE (TRAPEZOIDAL)
         lval = trapez_getrofy(Xsect, Y)
      CASE (TRIANGULAR)
         lval = triang_getrofy(Xsect, Y)
      CASE (PARABOLIC)
         lval = parab_getrofy(Xsect, Y)
      CASE (POWERFUNC)
         lval = powerfunc_getrofy(Xsect, Y)
      CASE DEFAULT
         lval = xsect_getrofa(Xsect, xsect_getaofy(Xsect, Y))
      END SELECT
      xsect_getrofy = REAL(lval, KIND=KIND(xsect_getrofy))
   END FUNCTION xsect_getrofy


   !
   !!=============================================================================
   !
   FUNCTION xsect_getrofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !           a = area (ft2)
      !  Output:  returns hydraulic radius (ft)
      !  Purpose: computes xsection's hydraulic radius at a given area.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: xsect_getrofa
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: cathy, lval
      !
      ! End of declarations
      !
      IF (A <= 0.0) THEN
         xsect_getrofa = 0.0
         RETURN
      END IF
      SELECT CASE (Xsect%datatype)
      CASE (HORIZ_ELLIPSE, VERT_ELLIPSE, ARCH, IRREGULAR, FILLED_CIRCULAR, CUSTOM) !(5.0.010 - LR)
         lval = xsect_getrofy(Xsect, xsect_getyofa(Xsect, A))

      CASE (RECT_CLOSED)
         lval = rect_closed_getrofa(Xsect, A)

      CASE (RECT_OPEN)
         lval = A / (Xsect%wmax + 2.0 * A / Xsect%wmax)

      CASE (RECT_TRIANG)
         lval = rect_triang_getrofa(Xsect, A)

      CASE (RECT_ROUND)
         lval = rect_round_getrofa(Xsect, A)

      CASE (MOD_BASKET)
         lval = mod_basket_getrofa(Xsect, A)

      CASE (TRAPEZOIDAL)
         lval = trapez_getrofa(Xsect, A)

      CASE (TRIANGULAR)
         lval = triang_getrofa(Xsect, A)

      CASE (PARABOLIC)
         lval = parab_getrofa(Xsect, A)

      CASE (POWERFUNC)
         lval = powerfunc_getrofa(Xsect, A)

      CASE DEFAULT
         cathy = xsect_getsofa(Xsect, A)
         IF (cathy < P_TINY .OR. A < P_TINY) THEN
            lval = 0.0
         ELSE
            lval = (cathy / A)**(3.0 / 2.0)
         END IF
      END SELECT
      xsect_getrofa = REAL(lval, KIND=KIND(xsect_getrofa))
   END FUNCTION xsect_getrofa


   !
   !=============================================================================

   FUNCTION xsect_getaofs(Xsect, S)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !           s = section factor (ft^(8/3))
      !  Output:  returns area (ft2)
      !  Purpose: computes xsection's area at a given section factor.
      !
      USE enums
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: xsect_getaofs
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: S
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: psi
      !
      ! End of declarations
      !

      psi = S / Xsect%sfull

      IF (S <= 0.0) THEN
         xsect_getaofs = 0.0
         RETURN
      END IF
      SELECT CASE (Xsect%datatype)
      CASE (DUMMY)
         xsect_getaofs = 0.0
         RETURN
      CASE (FORCE_MAIN, CIRCULAR) !(5.0.010 - LR)
         xsect_getaofs = circ_getaofs(Xsect, S)
         RETURN
      CASE (EGGSHAPED)
         xsect_getaofs = REAL(Xsect%afull * invlookup(psi, XS_S_EGG, N_S_EGG), KIND=KIND(&
               xsect_getaofs))
         RETURN
      CASE (HORSESHOE)
         xsect_getaofs = REAL(Xsect%afull * invlookup(psi, XS_S_HORSESHOE, N_S_HORSESHOE), KIND=&
               KIND(xsect_getaofs))
         RETURN
      CASE (GOTHIC)
         xsect_getaofs = REAL(Xsect%afull * invlookup(psi, XS_S_GOTHIC, N_S_GOTHIC), KIND=KIND(&
               xsect_getaofs))
         RETURN
      CASE (CATENARY)
         xsect_getaofs = REAL(Xsect%afull * invlookup(psi, XS_S_CATENARY, N_S_CATENARY), KIND=KIND(&
               xsect_getaofs))
         RETURN
      CASE (SEMIELLIPTICAL)
         xsect_getaofs = REAL(Xsect%afull * invlookup(psi, XS_S_SEMIELLIP, N_S_SEMIELLIP), KIND=&
               KIND(xsect_getaofs))
         RETURN
      CASE (BASKETHANDLE)
         xsect_getaofs = REAL(Xsect%afull * invlookup(psi, XS_S_BASKETHANDLE, N_S_BASKETHANDLE), &
               KIND=KIND(xsect_getaofs))
         RETURN
      CASE (SEMICIRCULAR)
         xsect_getaofs = REAL(Xsect%afull * invlookup(psi, XS_S_SEMICIRC, N_S_SEMICIRC), KIND=KIND(&
               xsect_getaofs))
         RETURN
      CASE DEFAULT
         xsect_getaofs = generic_getaofs(Xsect, S)
         RETURN
      END SELECT
   END FUNCTION xsect_getaofs


   !
   !=============================================================================

   FUNCTION xsect_getdsda(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !           a = area (ft2)
      !  Output:  returns derivative of section factor w.r.t. area (ft^2/3)
      !  Purpose: computes xsection's derivative of its section factor with
      !           respect to area at a given area.
      !
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: xsect_getdsda
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: lval
      !
      ! End of declarations
      !
      SELECT CASE (Xsect%datatype)
      CASE (FORCE_MAIN, CIRCULAR) !(5.0.010 - LR)
         lval = circ_getdsda(Xsect, A)

      CASE (EGGSHAPED)
         lval = tabular_getdsda(Xsect, A, XS_S_EGG, N_S_EGG)

      CASE (HORSESHOE)
         lval = tabular_getdsda(Xsect, A, XS_S_HORSESHOE, N_S_HORSESHOE)

      CASE (GOTHIC)
         lval = tabular_getdsda(Xsect, A, XS_S_GOTHIC, N_S_GOTHIC)

      CASE (CATENARY)
         lval = tabular_getdsda(Xsect, A, XS_S_CATENARY, N_S_CATENARY)

      CASE (SEMIELLIPTICAL)
         lval = tabular_getdsda(Xsect, A, XS_S_SEMIELLIP, N_S_SEMIELLIP)

      CASE (BASKETHANDLE)
         lval = tabular_getdsda(Xsect, A, XS_S_BASKETHANDLE, N_S_BASKETHANDLE)

      CASE (SEMICIRCULAR)
         lval = tabular_getdsda(Xsect, A, XS_S_SEMICIRC, N_S_SEMICIRC)

      CASE (RECT_CLOSED)
         lval = rect_closed_getdsda(Xsect, A)

      CASE (RECT_OPEN)
         lval = rect_open_getdsda(Xsect, A)

      CASE (RECT_TRIANG)
         lval = rect_triang_getdsda(Xsect, A)

      CASE (RECT_ROUND)
         lval = rect_round_getdsda(Xsect, A)

      CASE (MOD_BASKET)
         lval = mod_basket_getdsda(Xsect, A)

      CASE (TRAPEZOIDAL)
         lval = trapez_getdsda(Xsect, A)

      CASE (TRIANGULAR)
         lval = triang_getdsda(Xsect, A)

      CASE DEFAULT
         lval = generic_getdsda(Xsect, A)
      END SELECT
      xsect_getdsda = REAL(lval, KIND=KIND(xsect_getdsda))
   END FUNCTION xsect_getdsda


   !
   !=============================================================================

   FUNCTION xsect_getycrit(Xsect, Q)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !           q = flow rate (cfs)
      !  Output:  returns critical depth (ft)
      !  Purpose: computes critical depth at a specific flow rate.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: xsect_getycrit
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Q
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: q2g, r, y
      !
      ! End of declarations
      !

      q2g = sqr(Q) / GRAVITY

      IF (abs(q2g - 0.0) < P_TINY) THEN
         xsect_getycrit = 0.0
         RETURN
      END IF
      SELECT CASE (Xsect%datatype)
      CASE (DUMMY)
         xsect_getycrit = 0.0
         RETURN

      CASE (RECT_OPEN, RECT_CLOSED)
         ! --- analytical expression for yCritical is
         !     y = (q2g / w^2)^(1/3) where w = width
         y = (q2g / sqr(Xsect%wmax))**(1.0 / 3.0)
         !break

      CASE (TRIANGULAR)
         ! --- analytical expression for yCritical is
         !     y = (2 * q2g / s^2)^(1/5) where s = side slope
         y = (2.0 * q2g / sqr(Xsect%sbot))**(1.0 / 5.0)
         !break

      CASE (PARABOLIC)
         ! --- analytical expression for yCritical is
         !     y = (27/32 * q2g * c)^(1/4) where y = c*x^2
         !     is eqn. for parabola and 1/sqrt(c) = rBot
         y = (27.0 / 32.0 * q2g / sqr(Xsect%rbot))**(1.0 / 4.0)
         !break

      CASE (POWERFUNC)
         y = 1.0 / (2.0 * Xsect%sbot + 3.0)
         y = (q2g * (Xsect%sbot + 1.0) / sqr(Xsect%rbot))**y
         !break

      CASE DEFAULT
         ! --- first estimate yCritical for an equivalent circular conduit
         !     using 1.01 * (q2g / yFull)^(1/4)
         y = 1.01 * (q2g / Xsect%yfull)**(1.0 / 4.0)
         IF (y >= Xsect%yfull) y = 0.97 * Xsect%yfull

         ! --- then find ratio of conduit area to equiv. circular area
         r = Xsect%afull / (PI / 4.0 * sqr(Xsect%yfull))

         ! --- use interval enumeration method to find yCritical if
         !     area ratio not too far from 1.0
         IF (r >= 0.5 .AND. r <= 2.0) THEN
            y = getycritenum(Xsect, Q, y)
            ! --- otherwise use Ridder's root finding method
         ELSE
            y = getycritridder(Xsect, Q, y)
         END IF
      END SELECT

      ! --- do not allow yCritical to be > yFull
      xsect_getycrit = REAL(min(y, Xsect%yfull), KIND=KIND(xsect_getycrit))
   END FUNCTION xsect_getycrit


   !
   !=============================================================================

   FUNCTION generic_getaofs(Xsect, S)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to a cross section data structure
      !           s = section factor (ft^8/3)
      !  Output:  returns area (ft2)
      !  Purpose: finds area given section factor by
      !           solving S = A*(A/P(A))^(2/3) using Newton-Raphson iterations.
      !
      USE headers
      USE findroot
      !
      ! Function and Dummy argument declarations
      !
      REAL :: generic_getaofs
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: S
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: a, a1, a2, tol
      INTEGER :: lval
      !
      ! End of declarations
      !

      IF (S <= 0.0) THEN
         generic_getaofs = 0.0
         RETURN
      END IF

      ! --- if S is between sMax and sFull then
      !     bracket A between aFull and aMax
      IF ((S <= Xsect%smax .AND. S >= Xsect%sfull) .AND. Xsect%smax/=Xsect%sfull) THEN
         a1 = Xsect%afull ! do this because sFull < sMax
         a2 = xsect_getamax(Xsect)
         ! --- otherwise bracket A between 0 and aMax
      ELSE
         a1 = 0.0
         a2 = xsect_getamax(Xsect)
      END IF

      ! --- save S & xsect in global variables for access by evalSofA function
      XStar = Xsect
      SStar = S

      ! --- compute starting guess for A
      a = 0.5 * (a1 + a2)

      ! use the Newton-Raphson root finder function to find A
      tol = 0.0001 * Xsect%afull
      lval = findroot_newton(a1, a2, a, tol, evalsofa)
      generic_getaofs = REAL(a, KIND=KIND(generic_getaofs))
   END FUNCTION generic_getaofs


   !
   !=============================================================================

   SUBROUTINE evalsofa(A, F, Df)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   a = area
      !  Output:  f = root finding function
      !           df = derivative of root finding function
      !  Purpose: function used in conjunction with getAofS() that evaluates
      !           f = S(a) - s and df = dS(a)/dA.
      !
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: A
      REAL(KIND=REAL64), INTENT(INOUT) :: F
      REAL(KIND=REAL64), INTENT(INOUT) :: Df
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: s
      !
      ! End of declarations
      !
      s = xsect_getsofa(XStar, A)
      F = s - SStar
      Df = xsect_getdsda(XStar, A)
   END SUBROUTINE evalsofa


   !
   !=============================================================================

   FUNCTION tabular_getdsda(Xsect, A, Table, Nitems)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to cross section data structure
      !           a = area (ft2)
      !           table = ptr. to table of section factor v. normalized area
      !           nItems = number of equally spaced items in table
      !  Output:  returns derivative of section factor w.r.t. area (ft^2/3)
      !  Purpose: computes derivative of section factor w.r.t area
      !           using geometry tables.
      !

      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: tabular_getdsda
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      REAL(KIND=REAL64), INTENT(IN), DIMENSION(:) :: Table
      INTEGER, INTENT(IN) :: Nitems
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alpha, delta, dsda
      INTEGER :: i
      !
      ! End of declarations
      !

      alpha = A / Xsect%afull
      delta = 1.0 / (Nitems - 1)

      ! --- find which segment of table contains alpha
      i = int(alpha / delta)
      IF (i >= Nitems - 1) i = Nitems - 2

      ! --- compute slope from this interval of table
      dsda = (Table(i + 1) - Table(i)) / delta

      ! --- convert slope to un-normalized value
      tabular_getdsda = REAL(dsda * Xsect%sfull / Xsect%afull, KIND=KIND(tabular_getdsda))
   END FUNCTION tabular_getdsda


   !
   !!=============================================================================
   !
   FUNCTION generic_getdsda(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to cross section data structure
      !           a = area (ft2)
      !  Output:  returns derivative of section factor w.r.t. area (ft^2/3)
      !  Purpose: computes derivative of section factor w.r.t area
      !           using central difference approximation.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: generic_getdsda
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: a1, a2, alpha, alpha1, alpha2
      !
      ! End of declarations
      !

      alpha = A / Xsect%afull
      alpha1 = alpha - 0.001
      alpha2 = alpha + 0.001
      IF (alpha1 < 0.0) alpha1 = 0.0
      a1 = alpha1 * Xsect%afull
      a2 = alpha2 * Xsect%afull
      generic_getdsda = REAL((xsect_getsofa(Xsect, a2) - xsect_getsofa(Xsect, a1)) / (a2 - a1), &
            KIND=KIND(generic_getdsda))
   END FUNCTION generic_getdsda


   !
   !=============================================================================

   FUNCTION lookup(X, Table, Nitems)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   x = value of independent variable in a geometry table
      !           table = ptr. to geometry table
      !           nItems = number of equally spaced items in table
      !  Output:  returns value of dependent table variable
      !  Purpose: looks up a value in a geometry table (i.e., finds y given x).
      !

      !
      ! Function and Dummy argument declarations
      !
      REAL :: lookup
      REAL(KIND=REAL64), INTENT(IN) :: X
      REAL(KIND=REAL64), INTENT(IN), DIMENSION(:) :: Table
      INTEGER, INTENT(IN) :: Nitems
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: delta, x0, x1, y, y2
      INTEGER :: i
      !
      ! End of declarations
      !

      ! --- find which segment of table contains x
      delta = 1.0 / (Nitems - 1)
      i = int(X / delta)

      IF (i >= Nitems - 1) THEN
         lookup = REAL(Table(Nitems), KIND=KIND(lookup))
         RETURN
      END IF
      ! --- compute x at start and end of segment
      x0 = i * delta
      x1 = (i + 1) * delta

      i = i + 1 !this is needed as fortran array is one-based
      ! --- linearly interpolate a y-value
      y = Table(i) + (X - x0) * (Table(i + 1) - Table(i)) / delta

      ! --- use quadratic interpolation for low x value
      IF (i < 3) THEN
         y2 = y + (X - x0) * (X - x1) / (delta * delta) &
               * (Table(i) / 2.0 - Table(i + 1) + Table(i + 2) / 2.0)
         IF (y2 > 0.0) y = y2
      END IF
      IF (y < 0.0) y = 0.0
      lookup = REAL(y, KIND=KIND(lookup))
   END FUNCTION lookup


   !
   !=============================================================================

   FUNCTION invlookup(Y, Table, Nitems)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   y = value of dependent variable in a geometry table
      !           table = ptr. to geometry table
      !           nItems = number of equally spaced items in table
      !  Output:  returns value of independent table variable
      !  Purpose: performs inverse lookup in a geometry table (i.e., finds
      !           x given y).
      !
      !
      ! Function and Dummy argument declarations
      !
      REAL :: invlookup
      REAL(KIND=REAL64), INTENT(IN) :: Y
      REAL(KIND=REAL64), INTENT(IN), DIMENSION(:) :: Table
      INTEGER, INTENT(IN) :: Nitems
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: delta, x, x0, x1
      INTEGER :: i
      !
      ! End of declarations
      !

      ! --- locate table segment that contains y
      i = locate(Y, Table, Nitems)
      IF (i >= Nitems - 1) THEN
         invlookup = 1.0
         RETURN
      END IF
      ! --- compute x at start and end of segment
      delta = 1.0 / (Nitems - 1)
      x0 = i * delta
      x1 = x0 + delta

      ! --- linearly interpolate an x value
      x = x0 + (Y - Table(i)) * (x1 - x0) / (Table(i + 1) - Table(i))
      IF (x < 0.0) x = 0.0
      invlookup = REAL(x, KIND=KIND(invlookup))
   END FUNCTION invlookup


   !
   !!=============================================================================
   !
   FUNCTION locate(Y, Table, Nitems)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   y = value of dependent variable in a geometry table
      !           table = ptr. to geometry table
      !           nItems = number of equally spaced items in table
      !  Output:  returns index j of table such that table(j-1) <= y <= table(j)
      !  Purpose: uses bisection method to locate the lowest table index whose
      !           value does not exceed a given value.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: locate
      REAL(KIND=REAL64), INTENT(IN) :: Y
      REAL(KIND=REAL64), INTENT(IN), DIMENSION(:) :: Table
      INTEGER, INTENT(IN) :: Nitems
      !
      ! Local variable declarations
      !
      INTEGER :: j, j1, j2
      !
      ! End of declarations
      !

      j = 1
      j1 = 0
      j2 = Nitems

      DO j = 1, size(Table, 1) - 1
         IF (Y >= Table(j) .AND. Y <= Table(j + 1)) THEN
            locate = j
            RETURN
         END IF
      END DO
      IF (j == 1) THEN
         locate = 1
      ELSE
         locate = j - 1
      END IF

      !    do while ( j2 - j1 > 1)
      !        j = (j1 + j2) >> 1
      !        if ( y > table(j) ) then
      !           j1 = j
      !        else
      !           j2 = j
      !        end if
      !    end do
      !    locate = j - 1
   END FUNCTION locate


   !
   !!=============================================================================
   !
   FUNCTION getqcritical(Yc)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   yc = critical depth (ft)
      !  Output:  returns flow difference value (cfs)
      !  Purpose: finds difference between critical flow at depth yc and
      !           target value Qcritical
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL(KIND=REAL64) :: getqcritical
      REAL(KIND=REAL64), INTENT(IN) :: Yc
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: a, qc, w
      !
      ! End of declarations
      !
      a = xsect_getaofy(XStar, Yc)
      w = xsect_getwofy(XStar, Yc)
      qc = -QCritical

      IF (w > 0.0) qc = a * sqrt(GRAVITY * a / w) - QCritical
      getqcritical = qc
   END FUNCTION getqcritical


   !
   !=============================================================================

   FUNCTION getycritenum(Xsect, Q, Y0)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to cross section data structure
      !           q = critical flow rate (cfs)
      !           y0 = estimate of critical depth (ft)
      !  Output:  returns true critical depth (ft)
      !  Purpose: solves a * sqrt(a(y)*g / w(y)) - q for y using interval
      !           enumeration with starting guess of y0.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getycritenum
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Q
      REAL(KIND=REAL64), INTENT(IN) :: Y0
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dy, q0, qc, yc
      INTEGER :: i, i1
      !
      ! End of declarations
      !

      ! --- store reference to cross section in global pointer
      XStar = Xsect

      ! --- divide cross section depth into 25 increments and
      !     locate increment corresponding to initial guess y0
      dy = Xsect%yfull / 25.0
      i1 = int(Y0 / dy)

      ! --- evaluate critical flow at this increment
      QCritical = 0.0
      q0 = getqcritical(i1 * dy)

      ! --- initial flow lies below target flow
      IF (q0 < Q) THEN
         ! --- search each successive higher depth increment
         yc = Xsect%yfull
         Loop_1_1: DO i = i1 + 1, 25
            ! --- if critical flow at current depth is above target
            !     then use linear interpolation to compute critical depth
            qc = getqcritical(i * dy)
            IF (qc >= Q) THEN
               yc = ((Q - q0) / (qc - q0) + (i - 1) * 1.0) * dy
               !break
               EXIT Loop_1_1
            END IF
            q0 = qc
         END DO Loop_1_1
         ! --- initial flow lies above target flow
      ELSE
         ! --- search each successively lower depth increment
         yc = 0.0
         Loop_1_2: DO i = i1 - 1, 0, -1
            ! --- if critical flow at current depth is below target
            !     then use linear interpolation to compute critical depth
            qc = getqcritical(i * dy)
            IF (qc < Q) THEN
               yc = ((Q - qc) / (q0 - qc) + i * 1.0) * dy
               !break
               EXIT Loop_1_2
            END IF
            q0 = qc
         END DO Loop_1_2
      END IF
      getycritenum = REAL(yc, KIND=KIND(getycritenum))
   END FUNCTION getycritenum


   !
   !!=============================================================================

   FUNCTION getycritridder(Xsect, Q, Y0)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   xsect = ptr. to cross section data structure
      !           q = critical flow rate (cfs)
      !           y0 = estimate of critical depth (ft)
      !  Output:  returns true critical depth (ft)
      !  Purpose: solves a * sqrt(a(y)*g / w(y)) - q for y using Ridder's
      !           root finding method with starting guess of y0.
      !
      USE headers
      USE findroot
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getycritridder
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Q
      REAL(KIND=REAL64), INTENT(IN) :: Y0
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: q0, q1, q2, y1, y2, yc
      !
      ! End of declarations
      !

      y1 = 0.0
      y2 = 0.99 * Xsect%yfull

      ! --- store reference to cross section in global pointer
      XStar = Xsect

      ! --- check if critical flow at (nearly) full depth < target flow
      QCritical = 0.0
      q2 = getqcritical(y2)
      IF (q2 < Q) THEN
         getycritridder = REAL(Xsect%yfull, KIND=KIND(getycritridder))
         RETURN
      END IF

      ! --- evaluate critical flow at initial depth guess y0
      !     and at 1/2 of full depth
      q0 = getqcritical(Y0)
      q1 = getqcritical(0.5 * Xsect%yfull)

      ! --- adjust search interval on depth so it contains flow q
      IF (q0 > Q) THEN
         y2 = Y0
         IF (q1 < Q) y1 = 0.5 * Xsect%yfull
      ELSE
         y1 = Y0
         IF (q1 > Q) y2 = 0.5 * Xsect%yfull
      END IF

      ! --- save value of target critical flow in global variable
      QCritical = Q

      ! --- call Ridder root finding procedure with error tolerance
      !     of 0.001 ft. to find critical depth yc
      yc = findroot_ridder(y1, y2, 0.001D00, getqcritical)
      getycritridder = REAL(yc, KIND=KIND(getycritridder))
   END FUNCTION getycritridder


   !
   !
   !!=============================================================================
   !!  RECT_CLOSED fuctions
   !!=============================================================================
   !
   FUNCTION rect_closed_getsofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_closed_getsofa
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alfmax
      !
      ! End of declarations
      !

      ! --- if a > area corresponding to Smax then
      !     interpolate between sMax and Sfull
      alfmax = RECT_ALFMAX
      IF (A / Xsect%afull > alfmax) THEN
         rect_closed_getsofa = REAL(Xsect%smax + (Xsect%sfull - Xsect%smax) &
               * (A / Xsect%afull - alfmax) &
               & / (1.0 - alfmax), KIND=KIND(rect_closed_getsofa))
      ELSE
         ! --- otherwise use regular formula
         rect_closed_getsofa = REAL(A * (xsect_getrofa(Xsect, A)**(2.0 / 3.0)), KIND=KIND(&
               rect_closed_getsofa))
      END IF
   END FUNCTION rect_closed_getsofa


   !
   FUNCTION rect_closed_getdsda(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_closed_getdsda
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alfmax, alpha, r
      !
      ! End of declarations
      !

      ! --- if above level corresponding to sMax, then
      !     use slope between sFull & sMax
      alfmax = RECT_ALFMAX
      alpha = A / Xsect%afull
      IF (alpha > alfmax) THEN
         rect_closed_getdsda = REAL((Xsect%sfull - Xsect%smax) / ((1.0 - alfmax) * Xsect%afull), &
               KIND=KIND(rect_closed_getdsda))
         RETURN
      END IF

      ! --- for small a/aFull use generic central difference formula
      IF (alpha <= 1.0E-30) THEN
         rect_closed_getdsda = generic_getdsda(Xsect, A)
         RETURN
      END IF

      ! --- otherwise evaluate dSdA = (5/3 - (2/3)(dP/dA)R)R^(2/3)
      !     (where P = wetted perimeter & dPdA = 2/width)
      r = xsect_getrofa(Xsect, A)
      rect_closed_getdsda = REAL( &
            & (5.0 / 3.0 - (2.0 / 3.0) * (2.0 / Xsect%wmax) * r) * (r**(2.0 / 3.0)), KIND=KIND(&
            rect_closed_getdsda))
   END FUNCTION rect_closed_getdsda


   !
   FUNCTION rect_closed_getrofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_closed_getrofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: p
      !
      ! End of declarations
      !
      IF (A <= 0.0) THEN
         rect_closed_getrofa = 0.0
         RETURN
      END IF
      p = Xsect%wmax + 2.0 * A / Xsect%wmax ! Wetted Perim = width + 2*area/width
      IF (A / Xsect%afull > RECT_ALFMAX) p = p + (A / Xsect%afull - RECT_ALFMAX) &
            / (1.0 - RECT_ALFMAX) &
            & * Xsect%wmax

      rect_closed_getrofa = REAL(A / p, KIND=KIND(rect_closed_getrofa))
   END FUNCTION rect_closed_getrofa


   !
   !
   !!=============================================================================
   !!  RECT_OPEN fuctions
   !!=============================================================================
   !
   FUNCTION rect_open_getsofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_open_getsofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: r, y
      !
      ! End of declarations
      !

      y = A / Xsect%wmax
      r = A / (2.0 * y + Xsect%wmax)

      rect_open_getsofa = REAL(A * (r**(2.0 / 3.0)), KIND=KIND(rect_open_getsofa))
   END FUNCTION rect_open_getsofa


   !

   FUNCTION rect_open_getdsda(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_open_getdsda
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dpda, r
      !
      ! End of declarations
      !

      ! --- for small a/aFull use generic central difference formula
      IF (A / Xsect%afull <= 1.0E-30) THEN
         rect_open_getdsda = generic_getdsda(Xsect, A)
         RETURN
      END IF

      ! --- otherwise evaluate dSdA = (5/3 - (2/3)(dP/dA)R)R^(2/3)
      !     (where P = wetted perimeter)
      r = xsect_getrofa(Xsect, A)
      dpda = 2.0 / Xsect%wmax ! since P = geom2 + 2a/geom2
      rect_open_getdsda = REAL((5.0 / 3.0 - (2.0 / 3.0) * dpda * r) * (r**(2.0 / 3.0)), KIND=KIND(&
            rect_open_getdsda))
   END FUNCTION rect_open_getdsda


   !
   !
   !!=============================================================================
   !!  RECT_TRIANG fuctions
   !!=============================================================================
   !
   FUNCTION rect_triang_getyofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !TXsect* xsect, double a
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_triang_getyofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! End of declarations
      !
      ! below upper section
      IF (A <= Xsect%abot) THEN
         rect_triang_getyofa = REAL(sqrt(A / Xsect%sbot), KIND=KIND(rect_triang_getyofa))
         ! above bottom section
      ELSE
         rect_triang_getyofa = REAL(Xsect%ybot + (A - Xsect%abot) / Xsect%wmax, KIND=KIND(&
               rect_triang_getyofa))
      END IF
   END FUNCTION rect_triang_getyofa


   !
   FUNCTION rect_triang_getrofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !TXsect* xsect, double a
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_triang_getrofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alf, p, y
      !
      ! End of declarations
      !

      IF (A <= 0.0) THEN
         rect_triang_getrofa = 0.0
         RETURN
      END IF
      y = rect_triang_getyofa(Xsect, A)

      ! below upper section
      IF (y <= Xsect%ybot) THEN
         rect_triang_getrofa = REAL(A / (2.0 * y * Xsect%rbot), KIND=KIND(rect_triang_getrofa))
         RETURN
      END IF
      ! wetted perimeter without contribution of top surface
      p = 2.0 * Xsect%ybot * Xsect%rbot + 2.0 * (y - Xsect%ybot)

      ! top-surface contribution
      alf = (A / Xsect%afull) - RECT_TRIANG_ALFMAX
      IF (alf > 0.0) p = p + alf / (1.0 - RECT_TRIANG_ALFMAX) * Xsect%wmax
      rect_triang_getrofa = REAL(A / p, KIND=KIND(rect_triang_getrofa))
   END FUNCTION rect_triang_getrofa


   FUNCTION rect_triang_getsofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_triang_getsofa
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alfmax
      !
      ! End of declarations
      !

      ! --- if a > area corresponding to sMax, then
      !     interpolate between sMax and Sfull
      alfmax = RECT_TRIANG_ALFMAX
      IF (A / Xsect%afull > alfmax) THEN
         rect_triang_getsofa = REAL(Xsect%smax + (Xsect%sfull - Xsect%smax) &
               * (A / Xsect%afull - alfmax) &
               & / (1.0 - alfmax), KIND=KIND(rect_triang_getsofa))
         ! --- otherwise use regular formula
      ELSE
         rect_triang_getsofa = REAL(A * (rect_triang_getrofa(Xsect, A)**(2.0 / 3.0)), KIND=KIND(&
               rect_triang_getsofa))
      END IF
   END FUNCTION rect_triang_getsofa


   !
   FUNCTION rect_triang_getdsda(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_triang_getdsda
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alfmax, alpha, dpda, r
      !
      ! End of declarations
      !

      ! --- if a > area corresponding to sMax, then
      !     use slope between sFull & sMax
      alfmax = RECT_TRIANG_ALFMAX
      alpha = A / Xsect%afull
      IF (alpha > alfmax) THEN
         rect_triang_getdsda = REAL((Xsect%sfull - Xsect%smax) / ((1.0 - alfmax) * Xsect%afull), &
               KIND=KIND(rect_triang_getdsda))
         RETURN
      END IF

      ! --- use generic central difference method for very small a
      IF (alpha <= 1.0E-30) THEN
         rect_triang_getdsda = generic_getdsda(Xsect, A)
         RETURN
      END IF

      ! --- find deriv. of wetted perimeter
      IF (A > Xsect%abot) THEN
         dpda = 2.0 / Xsect%wmax ! for upper rectangle
      ELSE
         dpda = Xsect%rbot / sqrt(A * Xsect%sbot) ! for triang. bottom
      END IF

      ! --- get hyd. radius & evaluate section factor derivative formula
      r = rect_triang_getrofa(Xsect, A)
      rect_triang_getdsda = REAL((5.0 / 3.0 - (2.0 / 3.0) * dpda * r) * (r**(2.0 / 3.0)), KIND=KIND&
            (rect_triang_getdsda))
   END FUNCTION rect_triang_getdsda


   !
   FUNCTION rect_triang_getaofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_triang_getaofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !

      IF (Y <= Xsect%ybot) THEN
         rect_triang_getaofy = REAL(Y * Y * Xsect%sbot, KIND=KIND(rect_triang_getaofy))! below upper section
      ELSE
         rect_triang_getaofy = REAL( &
               & Xsect%abot + (Y - Xsect%ybot) * Xsect%wmax, KIND=KIND(rect_triang_getaofy))! above bottom section
      END IF
   END FUNCTION rect_triang_getaofy


   FUNCTION rect_triang_getrofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_triang_getrofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: p, y1
      !
      ! End of declarations
      !

      y1 = Y - Xsect%ybot
      IF (y1 <= 0.0) THEN ! below upper section
         rect_triang_getrofy = REAL(Xsect%sbot / (2.0 * Xsect%rbot), KIND=KIND(rect_triang_getrofy))
      ELSE ! above bottom section
         p = (2.0 * Xsect%ybot * Xsect%rbot) + (2.0 * y1)
         IF (Y >= Xsect%yfull) p = p + Xsect%wmax
         rect_triang_getrofy = REAL((Xsect%abot + y1 * Xsect%wmax) / p, KIND=KIND(&
               rect_triang_getrofy))
      END IF
   END FUNCTION rect_triang_getrofy


   FUNCTION rect_triang_getwofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_triang_getwofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !
      IF (Y <= Xsect%ybot) THEN
         rect_triang_getwofy = REAL(2.0 * Xsect%sbot * Y, KIND=KIND(rect_triang_getwofy))! below upper section
      ELSE
         rect_triang_getwofy = REAL(Xsect%wmax, KIND=KIND(rect_triang_getwofy))! above bottom section
      END IF
   END FUNCTION rect_triang_getwofy


   !
   !
   !!=============================================================================
   !!  RECT_ROUND fuctions
   !!=============================================================================
   !
   !!! --- The functions below were re-written to correctly account              !(5.0.014 - LR)
   !!!     for the case where the bottom curvature is less than that
   !!!     of a half circle.
   !
   FUNCTION rect_round_getyofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !TXsect* xsect, double a
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_round_getyofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alpha
      !
      ! End of declarations
      !
      !real(kind=dp) :: getYcircular

      ! --- if above circular bottom:
      IF (A > Xsect%abot) THEN
         rect_round_getyofa = REAL(Xsect%ybot + (A - Xsect%abot) / Xsect%wmax, KIND=KIND(&
               rect_round_getyofa))
         RETURN
      END IF

      ! --- otherwise use circular xsection method to find height
      alpha = A / (PI * Xsect%rbot * Xsect%rbot)
      IF (alpha < 0.04) THEN
         rect_round_getyofa = REAL((2.0 * Xsect%rbot) * getycircular(alpha), KIND=KIND(&
               rect_round_getyofa))!5.0.014 - LR)
         RETURN
      END IF

      rect_round_getyofa = REAL((2.0 * Xsect%rbot) * lookup(alpha, XS_Y_CIRC, N_Y_CIRC), KIND=KIND(&
            rect_round_getyofa))
   END FUNCTION rect_round_getyofa


   !
   FUNCTION rect_round_getrofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !TXsect* xsect, double a
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_round_getrofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: arg, p, theta1, y1
      !
      ! End of declarations
      !

      ! --- if above circular invert ...
      IF (A <= 0.0) THEN
         rect_round_getrofa = 0.0
         RETURN
      END IF
      IF (A > Xsect%abot) THEN
         ! wetted perimeter without contribution of top surface
         y1 = (A - Xsect%abot) / Xsect%wmax
         theta1 = 2.0 * asin(Xsect%wmax / 2.0 / Xsect%rbot)
         p = Xsect%rbot * theta1 + 2.0 * y1

         ! top-surface contribution
         arg = (A / Xsect%afull) - RECT_ROUND_ALFMAX
         IF (arg > 0.0) p = p + arg / (1.0 - RECT_ROUND_ALFMAX) * Xsect%wmax
         rect_round_getrofa = REAL(A / p, KIND=KIND(rect_round_getrofa))
         RETURN
      END IF

      ! --- if within circular invert ...
      y1 = rect_round_getyofa(Xsect, A)
      theta1 = 2.0 * acos(1.0 - y1 / Xsect%rbot)
      p = Xsect%rbot * theta1
      rect_round_getrofa = REAL(A / p, KIND=KIND(rect_round_getrofa))
   END FUNCTION rect_round_getrofa


   !
   FUNCTION rect_round_getsofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_round_getsofa
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: afull, alfmax, alpha, sfull
      !
      ! End of declarations
      !

      ! --- if a > area corresponding to sMax,
      !     interpolate between sMax and sFull
      alfmax = RECT_ROUND_ALFMAX

      IF (A / Xsect%afull > alfmax) THEN
         rect_round_getsofa = REAL(Xsect%smax + (Xsect%sfull - Xsect%smax) * (A / Xsect%afull - &
               alfmax) &
               & / (1.0 - alfmax), KIND=KIND(rect_round_getsofa))
         ! --- if above circular invert, use generic function
      ELSE IF (A > Xsect%abot) THEN
         rect_round_getsofa = REAL(A * (xsect_getrofa(Xsect, A)**(2.0 / 3.0)), KIND=KIND(&
               rect_round_getsofa))
         ! --- otherwise use circular xsection function applied
         !     to full circular shape of bottom section
      ELSE
         afull = PI * Xsect%rbot * Xsect%rbot
         alpha = A / afull
         sfull = Xsect%sbot

         ! --- use special function for small a/aFull
         IF (alpha < 0.04) THEN
            rect_round_getsofa = REAL(sfull * getscircular(alpha), KIND=KIND(rect_round_getsofa))
            ! --- otherwise use table
         ELSE
            rect_round_getsofa = REAL(sfull * lookup(alpha, XS_S_CIRC, N_S_CIRC), KIND=KIND(&
                  rect_round_getsofa))
         END IF
      END IF
   END FUNCTION rect_round_getsofa


   !
   FUNCTION rect_round_getdsda(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_round_getdsda
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alfmax, dpda, lval, r
      !
      ! End of declarations
      !

      ! --- if a > area corresponding to sMax, then
      !     use slope between sFull & sMax
      alfmax = RECT_ROUND_ALFMAX
      IF (A / Xsect%afull > alfmax) THEN
         lval = (Xsect%sfull - Xsect%smax) / ((1.0 - alfmax) * Xsect%afull)
         ! --- if above circular invert, use analytical function for dS/dA
      ELSE IF (A > Xsect%abot) THEN
         r = rect_round_getrofa(Xsect, A)
         dpda = 2.0 / Xsect%wmax ! d(wet perim)/dA for rect.
         lval = (5.0 / 3.0 - (2.0 / 3.0) * dpda * r) * (r**(2.0 / 3.0))
         ! --- otherwise use generic finite difference function
      ELSE
         lval = generic_getdsda(Xsect, A)
      END IF
      rect_round_getdsda = REAL(lval, KIND=KIND(rect_round_getdsda))
   END FUNCTION rect_round_getdsda


   !
   FUNCTION rect_round_getaofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL(KIND=REAL64) :: rect_round_getaofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: theta1
      !
      ! End of declarations
      !

      ! --- if above circular invert...
      IF (Y > Xsect%ybot) THEN
         rect_round_getaofy = Xsect%abot + (Y - Xsect%ybot) * Xsect%wmax
         RETURN
      END IF

      ! --- find area of circular section
      theta1 = 2.0 * acos(1.0 - Y / Xsect%rbot)
      rect_round_getaofy = 0.5 * Xsect%rbot * Xsect%rbot * (theta1 - sin(theta1))
   END FUNCTION rect_round_getaofy


   !
   FUNCTION rect_round_getrofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_round_getrofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: theta1
      !
      ! End of declarations
      !

      ! --- if above top of circular bottom, use RofA formula
      IF (Y <= 0.0) THEN
         rect_round_getrofy = 0.0
         RETURN
      END IF
      IF (Y > Xsect%ybot) THEN
         rect_round_getrofy = rect_round_getrofa(Xsect, rect_round_getaofy(Xsect, Y))
         RETURN
      END IF

      ! --- find hyd. radius of circular section
      theta1 = 2.0 * acos(1.0 - Y / Xsect%rbot)
      rect_round_getrofy = REAL(0.5 * Xsect%rbot * (1.0 - sin(theta1)) / theta1, KIND=KIND(&
            rect_round_getrofy))
   END FUNCTION rect_round_getrofy


   FUNCTION rect_round_getwofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: rect_round_getwofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !

      ! --- return width if depth above circular bottom section
      IF (Y > Xsect%ybot) THEN
         rect_round_getwofy = REAL(Xsect%wmax, KIND=KIND(rect_round_getwofy))
      ELSE
         ! --- find width of circular section
         rect_round_getwofy = REAL(2.0 * sqrt(Y * (2.0 * Xsect%rbot - Y)), KIND=KIND(&
               rect_round_getwofy))
      END IF
   END FUNCTION rect_round_getwofy


   !
   !
   !!=============================================================================
   !!  MOD_BASKETHANDLE fuctions
   !!=============================================================================
   !
   !!! --- The functions below were modified to accommodate a more               !(5.0.014 - LR)
   !!!     general type of modified baskethandle cross section
   !!!     that is the same as an upside down round rectangular shape.
   !
   !
   !! Note: the variables rBot, yBot, and aBot refer to properties of the
   !!       circular top portion of the cross-section (not the bottom)
   !
   FUNCTION mod_basket_getyofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: mod_basket_getyofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alpha, y1
      !
      ! End of declarations
      !

      ! --- water level below top of rectangular bottom
      IF (A <= Xsect%afull - Xsect%abot) THEN
         mod_basket_getyofa = REAL(A / Xsect%wmax, KIND=KIND(mod_basket_getyofa))
         RETURN
      END IF

      ! --- find unfilled top area / area of full circular top
      alpha = (Xsect%afull - A) / (PI * Xsect%rbot * Xsect%rbot)

      ! --- find unfilled height
      IF (alpha < 0.04) THEN
         y1 = getycircular(alpha)
      ELSE
         y1 = lookup(alpha, XS_Y_CIRC, N_Y_CIRC)
      END IF

      y1 = 2.0 * Xsect%rbot * y1

      ! --- return difference between full height & unfilled height
      mod_basket_getyofa = REAL(Xsect%yfull - y1, KIND=KIND(mod_basket_getyofa))
   END FUNCTION mod_basket_getyofa


   !
   FUNCTION mod_basket_getrofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: mod_basket_getrofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: p, theta1, y1
      !
      ! End of declarations
      !

      ! --- water level is below top of rectangular bottom
      !     return hyd. radius of rectangle
      IF (A <= Xsect%afull - Xsect%abot) THEN
         mod_basket_getrofa = REAL(A / (Xsect%wmax + 2.0 * A / Xsect%wmax), KIND=KIND(&
               mod_basket_getrofa))
         RETURN
      END IF

      ! --- find height of empty area
      y1 = Xsect%yfull - mod_basket_getyofa(Xsect, A)

      ! --- find angle of circular arc corresponding to this height
      theta1 = 2.0 * acos(1.0 - y1 / Xsect%rbot)

      ! --- find perimeter of wetted portion of circular arc
      !     (angle of full circular opening was stored in sBot)
      p = (Xsect%sbot - theta1) * Xsect%rbot

      ! --- add on wetted perimeter of bottom rectangular area
      y1 = Xsect%yfull - Xsect%ybot
      p = p + 2.0 * y1 + Xsect%wmax

      ! --- return area / wetted perimeter
      mod_basket_getrofa = REAL(A / p, KIND=KIND(mod_basket_getrofa))
   END FUNCTION mod_basket_getrofa


   !
   FUNCTION mod_basket_getdsda(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: mod_basket_getdsda
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dpda, r
      !
      ! End of declarations
      !

      ! --- if water level below top of rectangular bottom but not
      !     empty then use same code as for rectangular xsection
      IF (A <= Xsect%afull - Xsect%abot .AND. A / Xsect%afull > 1.0E-30) THEN
         r = A / (Xsect%wmax + 2.0 * A / Xsect%wmax)
         dpda = 2.0 / Xsect%wmax
         mod_basket_getdsda = REAL((5.0 / 3.0 - (2.0 / 3.0) * dpda * r) * (r**(2.0 / 3.0)), KIND=&
               KIND(mod_basket_getdsda))
         ! --- otherwise use generic function
      ELSE
         mod_basket_getdsda = generic_getdsda(Xsect, A)
      END IF
   END FUNCTION mod_basket_getdsda


   !
   FUNCTION mod_basket_getaofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: mod_basket_getaofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: a1, theta1, y1
      !
      ! End of declarations
      !

      ! --- if water level is below top of rectangular bottom
      !     return depth * width
      IF (Y <= Xsect%yfull - Xsect%ybot) THEN
         mod_basket_getaofy = REAL(Y * Xsect%wmax, KIND=KIND(mod_basket_getaofy))
         RETURN
      END IF

      ! --- find empty top circular area
      y1 = Xsect%yfull - Y
      theta1 = 2.0 * acos(1.0 - y1 / Xsect%rbot)
      a1 = 0.5 * Xsect%rbot * Xsect%rbot * (theta1 - sin(theta1))

      ! --- return difference between full and empty areas
      mod_basket_getaofy = REAL(Xsect%afull - a1, KIND=KIND(mod_basket_getaofy))
   END FUNCTION mod_basket_getaofy


   FUNCTION mod_basket_getwofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: mod_basket_getwofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: y1
      !
      ! End of declarations
      !

      ! --- if water level below top of rectangular bottom then return width
      IF (Y <= 0.0) THEN
         mod_basket_getwofy = 0.0
         RETURN
      END IF
      IF (Y <= Xsect%yfull - Xsect%ybot) THEN
         mod_basket_getwofy = REAL(Xsect%wmax, KIND=KIND(mod_basket_getwofy))
         RETURN
      END IF

      ! --- find width of empty top circular section
      y1 = Xsect%yfull - Y
      mod_basket_getwofy = REAL(2.0 * sqrt(y1 * (2.0 * Xsect%rbot - y1)), KIND=KIND(&
            mod_basket_getwofy))
   END FUNCTION mod_basket_getwofy


   !
   !
   !!=============================================================================
   !!  TRAPEZOIDAL fuctions
   !!
   !!  Note: yBot = width of bottom
   !!        sBot = avg. of side slopes
   !!        rBot = length of sides per unit of depth
   !!=============================================================================
   !
   FUNCTION trapez_getyofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: trapez_getyofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! End of declarations
      !

      IF (abs(Xsect%sbot - 0.0) < P_TINY) THEN
         trapez_getyofa = REAL(A / Xsect%ybot, KIND=KIND(trapez_getyofa))!(5.0.012 - LR)
      ELSE
         trapez_getyofa = REAL((sqrt(Xsect%ybot * Xsect%ybot + 4.0 * Xsect%sbot * A) - Xsect%ybot) &
               & / (2.0 * Xsect%sbot), KIND=KIND(trapez_getyofa))
      END IF
   END FUNCTION trapez_getyofa


   FUNCTION trapez_getrofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: trapez_getrofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! End of declarations
      !

      trapez_getrofa = REAL(A / (Xsect%ybot + trapez_getyofa(Xsect, A) * Xsect%rbot), KIND=KIND(&
            trapez_getrofa))
   END FUNCTION trapez_getrofa


   FUNCTION trapez_getdsda(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: trapez_getdsda
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dpda, r
      !
      ! End of declarations
      !

      ! --- use generic central difference method for very small a
      IF (A / Xsect%afull <= 1.0E-30) THEN
         trapez_getdsda = generic_getdsda(Xsect, A)
         RETURN
      END IF

      ! --- otherwise use analytical formula:
      !     dSdA = (5/3 - (2/3)(dP/dA)R)R^(2/3)
      r = trapez_getrofa(Xsect, A)
      dpda = Xsect%rbot / sqrt(Xsect%ybot * Xsect%ybot + 4.0 * Xsect%sbot * A)
      trapez_getdsda = REAL((5.0 / 3.0 - (2.0 / 3.0) * dpda * r) * (r**(2.0 / 3.0)), KIND=KIND(&
            trapez_getdsda))
   END FUNCTION trapez_getdsda


   FUNCTION trapez_getaofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: trapez_getaofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !
      trapez_getaofy = REAL((Xsect%ybot + Xsect%sbot * Y) * Y, KIND=KIND(trapez_getaofy))
   END FUNCTION trapez_getaofy


   FUNCTION trapez_getrofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: trapez_getrofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !

      IF (abs(Y - 0.0) < P_TINY) THEN
         trapez_getrofy = 0.0 !(5.0.022 - LR)
      ELSE
         trapez_getrofy = REAL(trapez_getaofy(Xsect, Y) / (Xsect%ybot + Y * Xsect%rbot), KIND=KIND(&
               trapez_getrofy))
      END IF
   END FUNCTION trapez_getrofy


   !
   FUNCTION trapez_getwofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: trapez_getwofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !
      trapez_getwofy = REAL(Xsect%ybot + 2.0 * Y * Xsect%sbot, KIND=KIND(trapez_getwofy))
   END FUNCTION trapez_getwofy


   !
   !
   !!=============================================================================
   !!  TRIANGULAR fuctions
   !!=============================================================================
   !
   FUNCTION triang_getyofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: triang_getyofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! End of declarations
      !

      triang_getyofa = REAL(sqrt(A / Xsect%sbot), KIND=KIND(triang_getyofa))
   END FUNCTION triang_getyofa


   FUNCTION triang_getrofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: triang_getrofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! End of declarations
      !

      triang_getrofa = REAL(A / (2.0 * triang_getyofa(Xsect, A) * Xsect%rbot), KIND=KIND(&
            triang_getrofa))
   END FUNCTION triang_getrofa


   FUNCTION triang_getdsda(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: triang_getdsda
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dpda, r
      !
      ! End of declarations
      !

      ! --- use generic finite difference method for very small a
      IF (A / Xsect%afull <= 1.0E-30) THEN
         triang_getdsda = generic_getdsda(Xsect, A)
         RETURN
      END IF

      ! --- evaluate dSdA = (5/3 - (2/3)(dP/dA)R)R^(2/3)
      r = triang_getrofa(Xsect, A)
      dpda = Xsect%rbot / sqrt(A * Xsect%sbot)
      triang_getdsda = REAL((5.0 / 3.0 - (2.0 / 3.0) * dpda * r) * (r**(2.0 / 3.0)), KIND=KIND(&
            triang_getdsda))
   END FUNCTION triang_getdsda


   FUNCTION triang_getaofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: triang_getaofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !

      triang_getaofy = REAL(Y * Y * Xsect%sbot, KIND=KIND(triang_getaofy))
   END FUNCTION triang_getaofy


   FUNCTION triang_getrofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: triang_getrofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !

      triang_getrofy = REAL((Y * Xsect%sbot) / (2.0 * Xsect%rbot), KIND=KIND(triang_getrofy))
   END FUNCTION triang_getrofy


   !
   FUNCTION triang_getwofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: triang_getwofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !
      triang_getwofy = REAL(2.0 * Xsect%sbot * Y, KIND=KIND(triang_getwofy))
   END FUNCTION triang_getwofy


   !
   !
   !!=============================================================================
   !!  PARABOLIC fuctions
   !!=============================================================================
   !
   FUNCTION parab_getyofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL(KIND=REAL64) :: parab_getyofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! End of declarations
      !
      parab_getyofa = ((3.0 / 4.0) * A / Xsect%rbot)**(2.0 / 3.0)
   END FUNCTION parab_getyofa


   FUNCTION parab_getrofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: parab_getrofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! End of declarations
      !
      IF (A <= 0.0) THEN
         parab_getrofa = 0.0
      ELSE
         parab_getrofa = REAL(A / parab_getpofy(Xsect, parab_getyofa(Xsect, A)), KIND=KIND(&
               parab_getrofa))
      END IF
   END FUNCTION parab_getrofa


   FUNCTION parab_getpofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL(KIND=REAL64) :: parab_getpofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: t, x
      !
      ! End of declarations
      !

      x = 2.0 * sqrt(Y) / Xsect%rbot
      t = sqrt(1.0 + x * x)

      parab_getpofy = 0.5 * Xsect%rbot * Xsect%rbot * (x * t + log(x + t))
   END FUNCTION parab_getpofy


   FUNCTION parab_getaofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: parab_getaofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !
      parab_getaofy = REAL((4.0 / 3.0 * Xsect%rbot * Y * sqrt(Y)), KIND=KIND(parab_getaofy))
   END FUNCTION parab_getaofy


   FUNCTION parab_getrofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: parab_getrofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !
      IF (Y <= 0.0) THEN
         parab_getrofy = 0.0
      ELSE
         parab_getrofy = REAL(parab_getaofy(Xsect, Y) / parab_getpofy(Xsect, Y), KIND=KIND(&
               parab_getrofy))
      END IF
   END FUNCTION parab_getrofy


   FUNCTION parab_getwofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: parab_getwofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !

      parab_getwofy = REAL(2.0 * Xsect%rbot * sqrt(Y), KIND=KIND(parab_getwofy))
   END FUNCTION parab_getwofy


   !
   !
   !!=============================================================================
   !!  POWERFUNC fuctions
   !!=============================================================================
   !
   FUNCTION powerfunc_getyofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL(KIND=REAL64) :: powerfunc_getyofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! End of declarations
      !

      powerfunc_getyofa = (A / Xsect%rbot)**(1.0 / (Xsect%sbot + 1.0))
   END FUNCTION powerfunc_getyofa


   !
   FUNCTION powerfunc_getrofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: powerfunc_getrofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! End of declarations
      !
      IF (A <= 0.0) THEN
         powerfunc_getrofa = 0.0
      ELSE
         powerfunc_getrofa = REAL(A / powerfunc_getpofy(Xsect, powerfunc_getyofa(Xsect, A)), KIND=&
               KIND(powerfunc_getrofa))
      END IF
   END FUNCTION powerfunc_getrofa


   FUNCTION powerfunc_getpofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: powerfunc_getpofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dx, dy, dy1, h, m, p, x1, x2, y1, y2
      !
      ! End of declarations
      !

      dy1 = 0.02 * Xsect%yfull
      h = (Xsect%sbot + 1.0) * Xsect%rbot / 2.0
      m = Xsect%sbot
      p = 0.0
      y1 = 0.0
      x1 = 0.0

      Loop_1_1: DO WHILE (.TRUE.)
         y2 = y1 + dy1
         IF (y2 > Y) y2 = Y
         x2 = h * (y2**m)
         dx = x2 - x1
         dy = y2 - y1
         p = p + sqrt(dx * dx + dy * dy)
         x1 = x2
         y1 = y2

         IF (y2 >= Y) EXIT Loop_1_1
         !} !while ( y2 < y )
      END DO Loop_1_1

      powerfunc_getpofy = REAL(2.0 * p, KIND=KIND(powerfunc_getpofy))
   END FUNCTION powerfunc_getpofy


   FUNCTION powerfunc_getaofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: powerfunc_getaofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !

      powerfunc_getaofy = REAL(Xsect%rbot * (Y**(Xsect%sbot + 1.0)), KIND=KIND(powerfunc_getaofy))
   END FUNCTION powerfunc_getaofy


   FUNCTION powerfunc_getrofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: powerfunc_getrofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !

      IF (Y <= 0.0) THEN
         powerfunc_getrofy = 0.0
      ELSE
         powerfunc_getrofy = powerfunc_getaofy(Xsect, Y) / powerfunc_getpofy(Xsect, Y)
      END IF
   END FUNCTION powerfunc_getrofy


   !
   FUNCTION powerfunc_getwofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: powerfunc_getwofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! End of declarations
      !

      powerfunc_getwofy = REAL((Xsect%sbot + 1.0) * Xsect%rbot * (Y**Xsect%sbot), KIND=KIND(&
            powerfunc_getwofy))
   END FUNCTION powerfunc_getwofy


   !
   !
   !!=============================================================================
   !!  CIRCULAR functions
   !!=============================================================================
   !
   FUNCTION circ_getyofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: circ_getyofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alpha
      !
      ! End of declarations
      !

      alpha = A / Xsect%afull

      ! --- use special function for small a/aFull
      IF (alpha < 0.04) THEN
         circ_getyofa = REAL(Xsect%yfull * getycircular(alpha), KIND=KIND(circ_getyofa))
         ! --- otherwise use table
      ELSE
         circ_getyofa = REAL(Xsect%yfull * lookup(alpha, XS_Y_CIRC, N_Y_CIRC), KIND=KIND(&
               circ_getyofa))
      END IF
   END FUNCTION circ_getyofa


   FUNCTION circ_getaofs(Xsect, S)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: circ_getaofs
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: S
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: psi
      !
      ! End of declarations
      !
      psi = S / Xsect%sfull
      IF (abs(psi - 0.0) < P_TINY) THEN
         circ_getaofs = 0.0
         RETURN
      END IF
      IF (psi >= 1.0) THEN
         circ_getaofs = REAL(Xsect%afull, KIND=KIND(circ_getaofs))
         RETURN
      END IF

      ! --- use special function for small s/sFull
      IF (psi <= 0.015) THEN
         circ_getaofs = REAL(Xsect%afull * getacircular(psi), KIND=KIND(circ_getaofs))
         ! --- otherwise use table
      ELSE
         circ_getaofs = REAL(Xsect%afull * invlookup(psi, XS_S_CIRC, N_S_CIRC), KIND=KIND(&
               circ_getaofs))
      END IF
   END FUNCTION circ_getaofs


   FUNCTION circ_getsofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64

      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: circ_getsofa
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alpha
      !
      ! End of declarations
      !
      alpha = A / Xsect%afull

      ! --- use special function for small a/aFull
      IF (alpha < 0.04) THEN
         circ_getsofa = REAL(Xsect%sfull * getscircular(alpha), KIND=KIND(circ_getsofa))
         ! --- otherwise use table
      ELSE
         circ_getsofa = REAL(Xsect%sfull * lookup(alpha, XS_S_CIRC, N_S_CIRC), KIND=KIND(&
               circ_getsofa))
      END IF
   END FUNCTION circ_getsofa


   FUNCTION circ_getdsda(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: circ_getdsda
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: alpha, dpda, p, r, theta
      !
      ! End of declarations
      !

      ! --- for near-zero area, use generic central difference formula
      alpha = A / Xsect%afull
      IF (alpha <= 1.0E-30) THEN
         circ_getdsda = 1.0E-30 !generic_getdSdA(xsect, a)

         ! --- for small a/aFull use analytical derivative
      ELSE IF (alpha < 0.04) THEN
         theta = getthetaofalpha(alpha)
         p = theta * Xsect%yfull / 2.0
         r = A / p
         dpda = 4.0 / Xsect%yfull / (1.0 - cos(theta))
         circ_getdsda = REAL((5.0 / 3.0 - (2.0 / 3.0) * dpda * r) * (r**(2.0 / 3.0)), KIND=KIND(&
               circ_getdsda))
         ! --- otherwise use generic tabular getdSdA
      ELSE
         circ_getdsda = tabular_getdsda(Xsect, A, XS_S_CIRC, N_S_CIRC)
      END IF
   END FUNCTION circ_getdsda


   !
   !!!!!!!!!!!!!!!!!!!!!!!!!
   !! This is an alternate method used in SWMM 4.4.
   !!!!!!!!!!!!!!!!!!!!!!!!!
   !/*
   !double circ_getdSdA(TXsect* xsect, double a)
   !{
   !    double alpha, a1, a2, da, s1, s2, ds
   !    alpha = a / xsect%aFull
   !    if ( alpha <= 1.0e-30 ) return 1.0e-30
   !    da = 0.002
   !    a1 = alpha - 0.001
   !    a2 = alpha + 0.001
   !    if ( a1 < 0.0 )
   !    {
   !            a1 = 0.0
   !            da = alpha + 0.001
   !    }
   !    s1 = getScircular(a1)
   !    s2 = getScircular(a2)
   !    ds = (s2 - s1) / da
   !    if ( ds <= 1.0e-30 ) ds = 1.0e-30
   !    return xsect%sFull * ds / xsect%aFull
   !}
   !*/
   !
   FUNCTION circ_getaofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: circ_getaofy
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: ynorm
      !
      ! End of declarations
      !
      ynorm = Y / Xsect%yfull
      circ_getaofy = REAL(Xsect%afull * lookup(ynorm, XS_A_CIRC, N_A_CIRC), KIND=KIND(circ_getaofy))
   END FUNCTION circ_getaofy


   !
   !
   !=============================================================================
   !  FILLED_CIRCULAR functions
   !=============================================================================

   FUNCTION filled_circ_getyofa(Xsect, A)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: filled_circ_getyofa
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: A
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: ma, y
      !
      ! End of declarations
      !

      ma = A

      ! --- temporarily remove filled portion of circle
      Xsect%yfull = Xsect%yfull + Xsect%ybot
      Xsect%afull = Xsect%afull + Xsect%abot
      ma = ma + Xsect%abot

      ! --- find depth in unfilled circle
      y = circ_getyofa(Xsect, ma)

      ! --- restore original values
      y = y - Xsect%ybot
      Xsect%yfull = Xsect%yfull - Xsect%ybot
      Xsect%afull = Xsect%afull - Xsect%abot
      filled_circ_getyofa = REAL(y, KIND=KIND(filled_circ_getyofa))
   END FUNCTION filled_circ_getyofa


   !
   FUNCTION filled_circ_getaofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: filled_circ_getaofy
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: a, ym
      !
      ! End of declarations
      !

      ! --- temporarily remove filled portion of circle
      Xsect%yfull = Xsect%yfull + Xsect%ybot
      Xsect%afull = Xsect%afull + Xsect%abot
      ym = ym + Xsect%ybot

      ! --- find area of unfilled circle
      a = circ_getaofy(Xsect, ym)

      ! --- restore original values
      a = a - Xsect%abot
      Xsect%yfull = Xsect%yfull - Xsect%ybot
      Xsect%afull = Xsect%afull - Xsect%abot
      filled_circ_getaofy = REAL(a, KIND=KIND(filled_circ_getaofy))
   END FUNCTION filled_circ_getaofy


   !
   FUNCTION filled_circ_getrofy(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !TXsect* xsect, double y
      USE headers
      USE xsectdat
      !
      ! Function and Dummy argument declarations
      !
      REAL :: filled_circ_getrofy
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: a, p, r, ym
      !
      ! End of declarations
      !
      ym = Y

      ! --- temporarily remove filled portion of circle
      Xsect%yfull = Xsect%yfull + Xsect%ybot
      Xsect%afull = Xsect%afull + Xsect%abot
      ym = ym + Xsect%ybot

      ! --- get area,  hyd. radius & wetted perimeter of unfilled circle
      a = circ_getaofy(Xsect, ym)
      r = 0.25 * Xsect%yfull * lookup(Y / Xsect%yfull, XS_R_CIRC, N_R_CIRC)
      p = (a / r)

      ! --- reduce area and wetted perimeter by amount of filled circle
      !     (rBot = filled perimeter, sBot = filled width)
      a = a - Xsect%abot
      p = p - Xsect%rbot + Xsect%sbot

      ! --- compute actual hyd. radius & restore xsect parameters
      r = a / p
      Xsect%yfull = Xsect%yfull - Xsect%ybot
      Xsect%afull = Xsect%afull - Xsect%abot

      filled_circ_getrofy = REAL(r, KIND=KIND(filled_circ_getrofy))
   END FUNCTION filled_circ_getrofy


   !
   !
   !!=============================================================================
   !!  Special functions for circular cross sections
   !!=============================================================================
   !
   FUNCTION getycircular(Alpha)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getycircular
      REAL(KIND=REAL64), INTENT(IN) :: Alpha
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: theta
      !
      ! End of declarations
      !
      IF (Alpha >= 1.0) THEN
         getycircular = 1.0
         RETURN
      END IF
      IF (Alpha <= 0.0) THEN
         getycircular = 0.0
         RETURN
      END IF
      IF (Alpha <= 1.0E-5) THEN
         theta = (37.6911 * Alpha)**(1.0 / 3.0)
         getycircular = REAL(theta * theta / 16.0, KIND=KIND(getycircular))
      END IF
      theta = getthetaofalpha(Alpha)
      getycircular = REAL((1.0 - cos(theta / 2.0)) / 2.0, KIND=KIND(getycircular))
   END FUNCTION getycircular


   !
   FUNCTION getscircular(Alpha)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE consts
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getscircular
      REAL(KIND=REAL64), INTENT(IN) :: Alpha
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: theta
      !
      ! End of declarations
      !
      IF (Alpha >= 1.0) THEN
         getscircular = 1.0
         RETURN
      END IF
      IF (Alpha <= 0.0) THEN
         getscircular = 0.0
         RETURN
      END IF
      IF (Alpha <= 1.0E-5) THEN
         theta = (37.6911 * Alpha)**(1.0 / 3.0)
         getscircular = REAL((theta**(13.0 / 3.0)) / 124.4797, KIND=KIND(getscircular))
         RETURN
      END IF
      theta = getthetaofalpha(Alpha)
      getscircular = REAL(((theta - sin(theta))**(5.0 / 3.0)) / (2.0 * PI) / (theta**(2.0 / 3.0)), &
            KIND=KIND(getscircular))
   END FUNCTION getscircular


   FUNCTION getacircular(Psi)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getacircular
      REAL(KIND=REAL64), INTENT(IN) :: Psi
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: theta
      !
      ! End of declarations
      !
      IF (Psi >= 1.0) THEN
         getacircular = 1.0
         RETURN
      END IF
      IF (Psi <= 0.0) THEN
         getacircular = 0.0
         RETURN
      END IF
      IF (Psi <= 1.0E-6) THEN
         theta = (124.4797 * Psi)**(3.0 / 13.0)
         getacircular = REAL(theta * theta * theta / 37.6911, KIND=KIND(getacircular))
      END IF
      theta = getthetaofpsi(Psi)
      getacircular = REAL((theta - sin(theta)) / (2.0 * PI), KIND=KIND(getacircular))
   END FUNCTION getacircular


   FUNCTION getthetaofalpha(Alpha)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getthetaofalpha
      REAL(KIND=REAL64), INTENT(IN) :: Alpha
      !
      ! Local variable declarations
      !
      REAL :: ap, d, theta, theta1
      INTEGER :: k
      !
      ! End of declarations
      !

      IF (Alpha > 0.04) THEN
         theta = REAL(1.2 + 5.08 * (Alpha - 0.04) / 0.96, KIND=KIND(theta))
      ELSE
         theta = REAL(0.031715 - 12.79384 * Alpha + 8.28479 * sqrt(Alpha), KIND=KIND(theta))
      END IF
      theta1 = theta
      ap = REAL((2.0 * PI) * Alpha, KIND=KIND(ap))
      DO k = 1, 40
         d = -(ap - theta + sin(theta)) / (1.0 - cos(theta))
         ! --- modification to improve convergence for large theta
         IF (d > 1.0) d = sign(1.0, d)
         theta = theta - d
         IF (abs(d) <= 0.0001) THEN
            getthetaofalpha = theta
            RETURN
         END IF
      END DO
      getthetaofalpha = theta1
   END FUNCTION getthetaofalpha


   !
   FUNCTION getthetaofpsi(Psi)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getthetaofpsi
      REAL(KIND=REAL64), INTENT(IN) :: Psi
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: ap, d, t3, theta, theta1, tt, tt23
      INTEGER :: k
      !
      ! End of declarations
      !

      IF (Psi > 0.90) THEN
         theta = 4.17 + 1.12 * (Psi - 0.90) / 0.176
      ELSE IF (Psi > 0.5) THEN
         theta = 3.14 + 1.03 * (Psi - 0.5) / 0.4
      ELSE IF (Psi > 0.015) THEN
         theta = 1.2 + 1.94 * (Psi - 0.015) / 0.485
      ELSE
         theta = 0.12103 - 55.5075 * Psi + 15.62254 * sqrt(Psi)
      END IF
      theta1 = theta
      ap = (2.0 * PI) * Psi

      DO k = 1, 40
         theta = abs(theta)
         tt = theta - sin(theta)
         tt23 = tt**(2.0 / 3.0)
         t3 = theta**(1.0 / 3.0)
         d = ap * theta / t3 - tt * tt23
         d = d / (ap * (2.0 / 3.0) / t3 - (5.0 / 3.0) * tt23 * (1.0 - cos(theta)))
         theta = theta - d
         IF (abs(d) <= 0.0001) THEN
            getthetaofpsi = REAL(theta, KIND=KIND(getthetaofpsi))
            RETURN
         END IF
      END DO
      getthetaofpsi = REAL(theta1, KIND=KIND(getthetaofpsi))
   END FUNCTION getthetaofpsi
   !
   !!=============================================================================

END MODULE modxsect
