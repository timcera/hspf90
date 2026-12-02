MODULE modlink
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   REAL(KIND=REAL64), PARAMETER :: MIN_DELTA_Z = 0.001
   !kind= 1

   !-----------------------------------------------------------------------------
   !  Constants
   !-----------------------------------------------------------------------------
   !kind= 2

CONTAINS ! minimum elevation change for conduit slopes (ft)

   !=============================================================================

   FUNCTION conduit_getinflow(J)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !  Output:  returns flow in link (cfs)
      !  Purpose: finds inflow to conduit from upstream node.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: conduit_getinflow
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: qin
      !
      ! End of declarations
      !

      IF (ARrlink(J)%qlimit > 0.0) qin = min(qin, ARrlink(J)%qlimit) !(5.0.012 - LR)
      conduit_getinflow = REAL(qin, KIND=KIND(conduit_getinflow))
   END FUNCTION conduit_getinflow


   !=============================================================================

   !!  New function added to release 5.0.015  !!                              !(5.0.015 - LR)

   FUNCTION conduit_getlength(J)
      !
      !  Input:   j = link index
      !  Output:  returns conduit's length (ft)
      !  Purpose: finds true length of a conduit.
      !
      !  Note: for irregular natural channels, user inputs length of main
      !        channel (for FEMA purposes) but program should use length
      !        associated with entire flood plain. Transect.lengthFactor
      !        is the ratio of these two lengths.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: conduit_getlength
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      INTEGER :: k, t
      !
      ! End of declarations
      !
      k = ARrlink(J)%subindex
      IF (ARrlink(J)%xsect%datatype/=IRREGULAR) THEN
         conduit_getlength = REAL(COnduit(k)%clength, KIND=KIND(conduit_getlength))
         RETURN
      END IF
      t = ARrlink(J)%xsect%TRansect
      IF (t < 0 .OR. t >= NObjects(E_TRANSECT)) THEN
         conduit_getlength = REAL(COnduit(k)%clength, KIND=KIND(conduit_getlength))
         RETURN
      END IF
      conduit_getlength = REAL(COnduit(k)%clength / TRansect(t)%lengthfactor, KIND=KIND(&
            conduit_getlength))
   END FUNCTION conduit_getlength


   !=============================================================================

   FUNCTION conduit_getlengthfactor(J, K, Roughness) !(5.0.010 - LR)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            REAL64
      !
      !  Input:   j = link index
      !           k = conduit index
      !           roughness = conduit Manning's n
      !  Output:  returns factor by which a conduit should be lengthened
      !  Purpose: computes amount of conduit lengthing to improve numerical stability.
      !
      !  The following form of the Courant criterion is used:
      !      L = t * v * (1 + Fr) / Fr
      !  where L = conduit length, t = time step, v = velocity, & Fr = Froude No.
      !  After substituting Fr = v / sqrt(gy), where y = flow depth, we get:
      !    L = t * ( sqrt(gy) + v )
      !

      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: conduit_getlengthfactor
      INTEGER, INTENT(IN) :: J
      INTEGER(KIND=INT16), INTENT(IN) :: K
      REAL(KIND=REAL64), INTENT(IN) :: Roughness
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: ratio, tstep, vfull, yfull
      !
      ! End of declarations
      !

      ! --- evaluate flow depth and velocity at full normal flow condition
      yfull = ARrlink(J)%xsect%yfull
      IF (xsect_isopen(ARrlink(J)%xsect%datatype)) yfull = ARrlink(J) &
            & %xsect%afull / xsect_getwofy(ARrlink(J)%xsect, yfull)
      ! !(5.0.010 - LR)
      vfull = PHI / Roughness * ARrlink(J)%xsect%sfull * sqrt(abs(COnduit(K)%SLOPE)) / ARrlink(J) &
            & %xsect%afull !(5.0.010 - LR)

      ! --- determine ratio of Courant length to actual length
      IF (abs(LEngtheningstep - 0.0) < P_TINY) THEN
         tstep = ROutestep
      ELSE
         tstep = min(ROutestep, LEngtheningstep)
      END IF
      ratio = (sqrt(GRAVITY * yfull) + vfull) * tstep / conduit_getlength(J) !(5.0.015 - LR)

      ! --- return max. of 1.0 and ratio
      IF (ratio > 1.0) THEN
         conduit_getlengthfactor = REAL(ratio, KIND=KIND(conduit_getlengthfactor))
         RETURN
      ELSE
         conduit_getlengthfactor = 1.0
         RETURN
      END IF
   END FUNCTION conduit_getlengthfactor


   !=============================================================================
   !! --- New function added for release 5.0.014 --- !!                       !(5.0.014 - LR)
   FUNCTION conduit_getslope(J) !(5.0.015 - LR)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !  Output:  returns conduit slope
      !  Purpose: computes conduit slope.
      !
      USE headers
      USE report
      !
      ! Function and Dummy argument declarations
      !
      REAL :: conduit_getslope
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: delta, elev1, elev2, mlength, mslope
      !
      ! End of declarations
      !
      !(5.0.015 - LR)
      mlength = conduit_getlength(J) !(5.0.015 - LR)

      ! --- check that elevation drop > minimum allowable drop
      elev1 = ARrlink(J)%offset1 + NOde(ARrlink(J)%node1)%invertelev
      elev2 = ARrlink(J)%offset2 + NOde(ARrlink(J)%node2)%invertelev
      delta = abs(elev1 - elev2)
      IF (delta < MIN_DELTA_Z) THEN
         CALL report_writewarningmsg(WARN04, ARrlink(J)%id) !(5.0.015 - LR)
         delta = MIN_DELTA_Z
      END IF

      ! --- elevation drop cannot exceed conduit length
      IF (delta >= mlength) THEN !(5.0.015 - LR)
         CALL report_writewarningmsg(WARN08, ARrlink(J)%id) !(5.0.017 - LR)
         mslope = delta / mlength !(5.0.017 - LR)
         ! --- slope = elev. drop / horizontal distance
      ELSE
         mslope = delta / sqrt(sqr(mlength) - sqr(delta)) !(5.0.015 - LR)
      END IF

      ! -- check that slope exceeds minimum allowable slope
      IF (MInslope > 0.0 .AND. mslope < MInslope) THEN
         CALL report_writewarningmsg(WARN05, ARrlink(J)%id) !(5.0.015 - LR)
         mslope = MInslope
      END IF

      ! --- change sign for adverse slope
      IF (elev1 < elev2) mslope = -1.0 * mslope

      conduit_getslope = REAL(mslope, KIND=KIND(conduit_getslope))
   END FUNCTION conduit_getslope


   !=============================================================================

   SUBROUTINE conduit_initstate(J, K)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16
      !
      !  Input:   j = link index
      !           k = conduit index
      !  Output:  none
      !  Purpose: sets initial conduit depth to normal depth of initial flow
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      INTEGER(KIND=INT16), INTENT(IN) :: K
      !
      ! End of declarations
      !

      ARrlink(J)%newdepth = link_getynorm(J, ARrlink(J)%q0 / COnduit(K)%barrels)
      ARrlink(J)%olddepth = ARrlink(J)%newdepth
   END SUBROUTINE conduit_initstate


   !=============================================================================

   SUBROUTINE conduit_reverse(J, K)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            REAL64
      !
      !  Input:   j = link index
      !           k = conduit index
      !  Output:  none
      !  Purpose: reverses direction of a conduit
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      INTEGER(KIND=INT16), INTENT(IN) :: K
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: closs, z
      INTEGER :: i
      !
      ! End of declarations
      !

      ! --- reverse end nodes
      i = ARrlink(J)%node1
      ARrlink(J)%node1 = ARrlink(J)%node2
      ARrlink(J)%node2 = INT(i, KIND=KIND(ARrlink(J)%node2))

      ! --- reverse node offsets
      z = ARrlink(J)%offset1
      ARrlink(J)%offset1 = ARrlink(J)%offset2
      ARrlink(J)%offset2 = z

      ! --- reverse loss coeffs.
      closs = ARrlink(J)%clossinlet
      ARrlink(J)%clossinlet = ARrlink(J)%clossoutlet
      ARrlink(J)%clossoutlet = closs

      ! --- reverse direction & slope
      COnduit(K)%SLOPE = (-1) * COnduit(K)%SLOPE
      !arrLink(j)%direction *= (signed char)-1
      ARrlink(J)%direction = INT(ARrlink(J)%direction * (-1), KIND=KIND(ARrlink(J)%direction))

      ! --- reverse initial flow value
      ARrlink(J)%q0 = (-1) * ARrlink(J)%q0
   END SUBROUTINE conduit_reverse


   !=============================================================================

   SUBROUTINE orifice_validate(J, K)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            REAL64
      !
      !  Input:   j = link index
      !           k = conduit index
      !  Output:  none
      !  Purpose: validates a conduit's properties.
      !
      USE headers
      USE forcemain
      USE modxsect
      USE swmm5futil
      USE report
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      INTEGER(KIND=INT16), INTENT(IN) :: K
      !
      ! Local variable declarations
      !
      INTEGER :: err = 0
      REAL(KIND=REAL64) :: timestep
      !
      ! End of declarations
      !

      ! --- check for valid xsection
      IF (ARrlink(J)%xsect%datatype/=RECT_CLOSED .AND. ARrlink(J)%xsect%datatype/=CIRCULAR) THEN
         err = ERR_REGULATOR_SHAPE
      END IF
      ! if ( err > 0 ) then

      !    report_writeErrorMsg(err, arrLink(j)%ID);
      !     return
      !  end if

      ! --- check for negative offset                                           //(5.0.012 - LR)
      !//(5.0.012 - LR)
      IF (ARrlink(J)%offset1 < 0.0) ARrlink(J)%offset1 = 0.0
      ! --- compute partial flow adjustment
      CALL orifice_setsetting(J, timestep)
      !//(5.0.010 - LR)

      ! --- compute an equivalent length
      ORifice(K)%LENGTH = 2.0 * ROutestep * sqrt(GRAVITY * ARrlink(J)%xsect%yfull)
      ORifice(K)%LENGTH = max(200.0_REAL64, ORifice(K)%LENGTH)
      ORifice(K)%surfarea = 0.0
   END SUBROUTINE orifice_validate


   SUBROUTINE weir_validate(J, K)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            INT8, &
            REAL64
      !
      !  Input:   j = link index
      !           k = conduit index
      !  Output:  none
      !  Purpose: validates a conduit's properties.
      !
      USE headers
      USE forcemain
      USE modxsect
      USE swmm5futil
      USE report
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      INTEGER(KIND=INT16), INTENT(IN) :: K
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dire, head, q, q1, q2
      INTEGER :: err = 0
      LOGICAL(KIND=INT8) :: noflapgate = .FALSE.
      !
      ! End of declarations
      !

      ! real(kind=dp) :: lengthFactor, roughness, mSlope                    !(5.0.018 - LR)

      dire = 1.0

      SELECT CASE (WEir(K)%datatype)
      CASE (TRANSVERSE_WEIR)

      CASE (SIDEFLOW_WEIR)
         IF (ARrlink(J)%xsect%datatype/=RECT_OPEN) err = ERR_REGULATOR_SHAPE
         WEir(K)%SLOPE = 0.0

      CASE (VNOTCH_WEIR)
         IF (ARrlink(J)%xsect%datatype/=TRIANGULAR) THEN
            err = ERR_REGULATOR_SHAPE
         ELSE

            WEir(K)%SLOPE = ARrlink(J)%xsect%sbot !//(5.0.010 - LR)
         END IF
      CASE (TRAPEZOIDAL_WEIR)
         IF (ARrlink(J)%xsect%datatype/=TRAPEZOIDAL) THEN
            err = ERR_REGULATOR_SHAPE
         ELSE

            WEir(K)%SLOPE = ARrlink(J)%xsect%sbot ! //(5.0.010 - LR)
         END IF
      END SELECT

      IF (err > 0) THEN

         CALL report_writeerrormsg(err, ARrlink(J)%id)
         RETURN
      END IF

      IF (ARrlink(J)%offset1 < 0.0) ARrlink(J)%offset1 = 0.0
      !//(5.0.012 - LR)

      ! // --- compute an equivalent length
      WEir(K)%LENGTH = 2.0 * ROutestep * sqrt(GRAVITY * ARrlink(J)%xsect%yfull)
      !Weir(k)%length = MAX(200.0, Weir(k)%length);
      IF (WEir(K)%LENGTH > 200) WEir(K)%LENGTH = 200
      !//(5.0.012 - LR)
      WEir(K)%surfarea = 0.0
      !--- find flow through weir when water level equals weir height
      head = ARrlink(J)%xsect%yfull
      CALL weir_getflow(J, K, head, dire, noflapgate, q1, q2)
      !weir_getFlow(j, k, head, 1.0, FALSE, &q1, &q2);                            //(5.0.012 - LR)
      q = q1 + q2

      ! --- compute equivalent orifice coeff. (for CFS flow units)
      head = head / 2.0
      WEir(K)%csurcharge = q / sqrt(head)

   END SUBROUTINE weir_validate


   SUBROUTINE conduit_validate(J, K)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            REAL64
      !
      !  Input:   j = link index
      !           k = conduit index
      !  Output:  none
      !  Purpose: validates a conduit's properties.
      !
      USE headers
      USE forcemain
      USE modxsect
      USE swmm5futil
      USE report
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      INTEGER(KIND=INT16), INTENT(IN) :: K
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: aa, lengthfactor, mslope, roughness
      !
      ! End of declarations
      !

      !real(kind=dpl) :: forcemain_getEquivN, forcemain_getRoughFactor
      ! --- if custom xsection, then set its parameters                         !(5.0.010 - LR)
      !(5.0.018 - LR)
      IF (ARrlink(J)%xsect%datatype == CUSTOM) CALL xsect_setcustomxsectparams(ARrlink(J)%xsect)
      !(5.0.010 - LR)

      ! --- if irreg. xsection, assign transect roughness to conduit
      IF (ARrlink(J)%xsect%datatype == IRREGULAR) THEN
         CALL xsect_setirregxsectparams(ARrlink(J)%xsect)
         COnduit(K)%roughness = TRansect(ARrlink(J)%xsect%TRansect)%roughness
      END IF

      ! --- if force main xsection, adjust units on D-W roughness height        !(5.0.010 - LR)
      IF (ARrlink(J)%xsect%datatype == FORCE_MAIN) THEN !(5.0.010 - LR)
         IF (FOrcemaineqn == D_W) ARrlink(J)%xsect%rbot = ARrlink(J)%xsect%rbot / ucf(RAINDEPTH)
         !(5.0.010 - LR)
         IF (ARrlink(J)%xsect%rbot <= 0.0) CALL report_writeerrormsg(ERR_XSECT, ARrlink(J)%id)
         !(5.0.010 - LR)
      END IF !(5.0.010 - LR)

      ! --- check for valid length & roughness
      IF (COnduit(K)%clength <= 0.0) CALL report_writeerrormsg(ERR_LENGTH, ARrlink(J)%id)
      IF (COnduit(K)%roughness <= 0.0) CALL report_writeerrormsg(ERR_ROUGHNESS, ARrlink(J)%id)
      IF (COnduit(K)%barrels <= 0) CALL report_writeerrormsg(ERR_BARRELS, ARrlink(J)%id)

      ! --- check for valid xsection
      IF (ARrlink(J)%xsect%datatype/=DUMMY) THEN
         IF (ARrlink(J)%xsect%datatype < 0) THEN
            CALL report_writeerrormsg(ERR_NO_XSECT, ARrlink(J)%id)
         ELSE IF (ARrlink(J)%xsect%afull <= 0.0) THEN
            CALL report_writeerrormsg(ERR_XSECT, ARrlink(J)%id)
         END IF
      END IF
      IF (ERrorcode/=0) RETURN

      ! --- check for negative offsets                                          !(5.0.012 - LR)
      IF (ARrlink(J)%offset1 < 0.0) THEN
         CALL report_writewarningmsg(WARN03, ARrlink(J)%id) !(5.0.015 - LR)
         ARrlink(J)%offset1 = 0.0 !(5.0.012 - LR)
      END IF
      IF (ARrlink(J)%offset2 < 0.0) THEN
         CALL report_writewarningmsg(WARN03, ARrlink(J)%id) !(5.0.015 - LR)
         ARrlink(J)%offset2 = 0.0 !(5.0.012 - LR)
      END IF

      ! --- adjust conduit offsets for partly filled circular xsection
      IF (ARrlink(J)%xsect%datatype == FILLED_CIRCULAR) THEN
         ARrlink(J)%offset1 = ARrlink(J)%offset1 + ARrlink(J)%xsect%ybot
         ARrlink(J)%offset2 = ARrlink(J)%offset2 + ARrlink(J)%xsect%ybot
      END IF

      ! --- compute conduit mSlope
      mslope = conduit_getslope(J) !(5.0.018 - LR)
      COnduit(K)%SLOPE = mslope !(5.0.018 - LR)

      ! --- reverse orientation of conduit if using dynamic wave routing
      !     and mSlope is negative
      IF (ROutemodel == DW .AND. mslope < 0.0 .AND. ARrlink(J)%xsect%datatype/=DUMMY) THEN
         CALL conduit_reverse(J, K)
      END IF
      ! !(5.0.018 - LR)

      ! --- get equivalent Manning roughness for Force Mains                    !(5.0.010 - LR)
      !     for use when pipe is partly full                                    !(5.0.010 - LR)
      roughness = COnduit(K)%roughness !(5.0.010 - LR)
      !(5.0.010 - LR)
      !(5.0.010 - LR)
      IF (ROutemodel == DW .AND. ARrlink(J)%xsect%datatype == FORCE_MAIN) THEN
         roughness = forcemain_getequivn(J, K)
      END IF
      !(5.0.010 - LR)

      ! --- adjust roughness for meandering natural channels                    !(5.0.015 - LR)
      IF (ARrlink(J)%xsect%datatype == IRREGULAR) THEN
         lengthfactor = TRansect(ARrlink(J)%xsect%TRansect)%lengthfactor
         roughness = roughness * sqrt(lengthfactor)
      END IF

      ! --- lengthen conduit if lengthening option is in effect
      lengthfactor = 1.0 !(5.0.015 - LR)
      IF (ROutemodel == DW .AND. LEngtheningstep > 0.0 .AND. ARrlink(J)%xsect%datatype/=DUMMY) THEN
         lengthfactor = conduit_getlengthfactor(J, K, roughness)
      END IF
      !(5.0.010 - LR)

      IF (abs(lengthfactor - 1.0) > P_TINY) THEN !lengthFactor /= 1.0    !(5.0.015 - LR)
         !Conduit(k).modLength = lengthFactor * Conduit(k).length             !(5.0.015 - LR)
         COnduit(K)%modlength = lengthfactor * conduit_getlength(J) !(5.0.015 - LR)
         mslope = mslope / lengthfactor !(5.0.018 - LR)
         roughness = roughness / sqrt(lengthfactor) !(5.0.015 - LR)
      END IF !(5.0.015 - LR)

      ! --- compute roughness factor used when computing friction               !(5.0.010 - LR)
      !     mSlope term in Dynamic Wave flow routing                             !(5.0.010 - LR)

      ! --- special case for non-Manning Force Mains                            !(5.0.010 - LR)
      !     (roughness factor for full flow is saved in xsect.sBot)             !(5.0.010 - LR)
      !(5.0.010 - LR)
      !(5.0.010 - LR)
      IF (ROutemodel == DW .AND. ARrlink(J)%xsect%datatype == FORCE_MAIN) ARrlink(J) &
            & %xsect%sbot = forcemain_getroughfactor(J, lengthfactor)
      !(5.0.010 - LR)
      COnduit(K)%roughfactor = GRAVITY * sqr(roughness / PHI) !(5.0.010 - LR)

      ! --- compute full flow through cross section
      IF (ARrlink(J)%xsect%datatype == DUMMY) THEN
         COnduit(K)%beta = 0.0
      ELSE
         COnduit(K)%beta = PHI * sqrt(abs(mslope)) / roughness !(5.0.018 - LR)
      END IF
      ARrlink(J)%qfull = ARrlink(J)%xsect%sfull * COnduit(K)%beta
      COnduit(K)%qmax = ARrlink(J)%xsect%smax * COnduit(K)%beta

      ! --- see if flow is supercritical most of time
      !     by comparing normal & critical velocities.
      !     (factor of 0.3 is for circular pipe 95% full)
      ! NOTE: this factor was used in the past for a modified version of        !(5.0.014 - LR)
      !       Kinematic Wave routing but is now deprecated.                     !(5.0.014 - LR)
      aa = COnduit(K)%beta / sqrt(32.2) * (ARrlink(J)%xsect%yfull**0.1666667) * 0.3
      IF (aa >= 1.0) THEN
         COnduit(K)%supercritical = .TRUE.
      ELSE
         COnduit(K)%supercritical = .FALSE.
      END IF

      ! --- set value of hasLosses flag
      IF (ARrlink(J)%clossinlet == 0.0 .AND. ARrlink(J)%clossoutlet == 0.0 .AND. ARrlink(J) &
            & %clossavg == 0.0) THEN
         COnduit(K)%haslosses = .FALSE.
      ELSE
         COnduit(K)%haslosses = .TRUE.
      END IF
   END SUBROUTINE conduit_validate


   !=============================================================================

   !!  New function added  !!                                                 !(5.0.012 - LR)
   !!  Function modified   !!                                                 !(5.0.016 - LR)

   SUBROUTINE link_convertoffsets(J)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !  Output:  none
      !  Purpose: converts offset elevations to offset heights for a link.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: elev
      !
      ! End of declarations
      !

      elev = NOde(ARrlink(J)%node1)%invertelev
      ARrlink(J)%offset1 = link_getoffsetheight(J, ARrlink(J)%offset1, elev)
      IF (ARrlink(J)%datatype == E_CONDUIT) THEN
         elev = NOde(ARrlink(J)%node2)%invertelev
         ARrlink(J)%offset2 = link_getoffsetheight(J, ARrlink(J)%offset2, elev)
      ELSE
         ARrlink(J)%offset2 = ARrlink(J)%offset1
      END IF
   END SUBROUTINE link_convertoffsets


   !=============================================================================

   !!  ------  This function was completely re-written.  ------  !!           !(5.0.014 - LR)

   FUNCTION link_getfroude(J, V, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           v = flow velocity (fps)
      !           y = flow depth (ft)
      !  Output:  returns Froude Number
      !  Purpose: computes Froude Number for given velocity and flow depth
      !

      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: link_getfroude
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: V
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: ym
      !
      ! End of declarations
      !
      ym = Y

      !TXsect*  xsect = &arrLink(j)%xsect

      ! --- return 0 if link is not a conduit
      IF (ARrlink(J)%datatype/=E_CONDUIT) THEN
         link_getfroude = 0.0
         RETURN
      END IF

      ! --- return 0 if link empty or closed conduit is full
      IF (ym <= FUDGE) THEN
         link_getfroude = 0.0
         RETURN
      END IF
      IF (.NOT.xsect_isopen(ARrlink(J)%xsect%datatype) .AND. ARrlink(J)%xsect%yfull - ym <= FUDGE) &
            & THEN
         link_getfroude = 0.0
         RETURN
      END IF

      ! --- compute hydraulic depth
      ym = xsect_getaofy(ARrlink(J)%xsect, ym) / xsect_getwofy(ARrlink(J)%xsect, ym)

      ! --- compute Froude No.
      link_getfroude = REAL(abs(V) / sqrt(GRAVITY * ym), KIND=KIND(link_getfroude))
   END FUNCTION link_getfroude


   !=============================================================================

   FUNCTION link_getinflow(J)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !  Output:  returns link flow rate (cfs)
      !  Purpose: finds total flow entering a link during current time step.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: link_getinflow
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64), EXTERNAL :: node_getoutflow
      !
      ! End of declarations
      !
      IF (ARrlink(J)%setting == 0 .OR. ARrlink(J)%isclosed) THEN
         link_getinflow = 0.0
         RETURN
      END IF
      SELECT CASE (ARrlink(J)%datatype)
      CASE (E_CONDUIT)
         link_getinflow = conduit_getinflow(J)
      CASE (E_PUMP)
         !link_getInflow = pump_getInflow(j)
      CASE (E_ORIFICE)
         link_getinflow = orifice_getinflow(J)
      CASE (E_WEIR)
         link_getinflow = weir_getinflow(J)
      CASE (E_OUTLET)
         link_getinflow = outlet_getinflow(J)
      CASE DEFAULT
         link_getinflow = REAL(node_getoutflow(ARrlink(J)%node1, J), KIND=KIND(link_getinflow))
      END SELECT
   END FUNCTION link_getinflow


   !=============================================================================

   !!  New function added  !!                                                 !(5.0.012 - LR)

   FUNCTION link_getoffsetheight(J, Offset, Elev)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           offset = link elevation offset (ft)
      !           elev   = node invert elevation (ft)
      !  Output:  returns offset distance above node invert (ft)
      !  Purpose: finds offset height for one end of a link.
      !
      USE headers
      USE report
      !
      ! Function and Dummy argument declarations
      !
      REAL :: link_getoffsetheight
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Offset
      REAL(KIND=REAL64), INTENT(IN) :: Elev
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: moffset
      !
      ! End of declarations
      !
      moffset = Offset

      IF (moffset == MISSING) THEN
         link_getoffsetheight = 0.0
         RETURN
      END IF
      moffset = moffset - Elev
      IF (moffset >= 0.0) THEN
         link_getoffsetheight = REAL(moffset, KIND=KIND(link_getoffsetheight))
         RETURN
      END IF
      IF (moffset >= -MIN_DELTA_Z) THEN
         link_getoffsetheight = 0.0
         RETURN
      END IF
      CALL report_writewarningmsg(WARN03, ARrlink(J)%id)
      link_getoffsetheight = 0.0
   END FUNCTION link_getoffsetheight


   !=============================================================================

   !!  New function added to release 5.0.015  !!                              !(5.0.015 - LR)

   FUNCTION link_getlength(J)
      !
      !  Input:   j = link index
      !  Output:  returns length (ft)
      !  Purpose: finds true length of a link.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: link_getlength
      INTEGER, INTENT(IN) :: J
      !
      ! End of declarations
      !
      IF (ARrlink(J)%datatype == E_CONDUIT) THEN
         link_getlength = conduit_getlength(J)
      ELSE
         link_getlength = 0.0
      END IF
   END FUNCTION link_getlength


   !=============================================================================

   !!  New function added to compute power consumption !!                     !(5.0.012 - LR)
   FUNCTION link_getpower(J)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !  Output:  returns power consumed by link in kwatts
      !  Purpose: computes power consumed by head loss (or head gain) of
      !           water flowing through a link
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: link_getpower
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dh, lval, q
      INTEGER :: n1, n2
      !
      ! End of declarations
      !

      n1 = ARrlink(J)%node1
      n2 = ARrlink(J)%node2
      dh = (NOde(n1)%invertelev + NOde(n1)%newdepth) - (NOde(n2)%invertelev + NOde(n2)%newdepth)
      q = abs(ARrlink(J)%newflow)

      lval = abs(dh) * q / 8.814 * KWPERHP
      link_getpower = REAL(lval, KIND=KIND(link_getpower))
   END FUNCTION link_getpower


   !=============================================================================

   SUBROUTINE link_getresults(J, F, X)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           f = time weighting factor
      !  Output:  x = array of weighted results
      !  Purpose: retrieves time-weighted average of old and new results for a link.
      !
      USE headers
      USE swmm5futil
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: F
      REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(:) :: X
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: c, f1, fr, q, v, y
      INTEGER :: p
      !
      ! End of declarations
      !

      ! pollutant index
      ! ! depth
      ! ! flow
      ! ! velocity
      ! ! Froude no.
      f1 = 1.0 - F
      ! capacity or concentration

      y = f1 * ARrlink(J)%olddepth + F * ARrlink(J)%newdepth
      q = f1 * ARrlink(J)%oldflow + F * ARrlink(J)%newflow
      v = link_getvelocity(J, q, y)
      fr = link_getfroude(J, v, y)
      c = 0.0
      IF (ARrlink(J)%datatype/=E_PUMP .AND. ARrlink(J)%xsect%datatype/=DUMMY) THEN !(5.0.022 - LR)
         IF (ARrlink(J)%setting == 0.0) THEN
            y = 0.0 !(5.0.022 - LR)
         ELSE
            c = y / (ARrlink(J)%xsect%yfull * ARrlink(J)%setting) !(5.0.022 - LR)
         END IF
      END IF !(5.0.022 - LR)

      y = y * ucf(LENGTH)
      q = q * ucf(FLOW) * ARrlink(J)%direction !(double)
      v = v * ucf(LENGTH) * ARrlink(J)%direction !(double)
      X(LINK_DEPTH) = y !(float)
      X(LINK_FLOW) = q !(float)
      X(LINK_VELOCITY) = v !(float)
      X(LINK_FROUDE) = fr !(float)
      X(LINK_CAPACITY) = c !(float)
      DO p = 1, NObjects(E_POLLUT)
         c = f1 * ARrlink(J)%oldqual(p) + F * ARrlink(J)%newqual(p)
         X(LINK_QUAL + p - 1) = c !(float)
      END DO
   END SUBROUTINE link_getresults


   !=============================================================================

   FUNCTION link_getvelocity(J, Aflow, Depth)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j     = link index
      !           flow  = link flow rate (cfs)
      !           depth = link flow depth (ft)
      !  Output:  returns flow velocity (fps)
      !  Purpose: finds flow velocity given flow and depth.
      !
      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: link_getvelocity
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Aflow
      REAL(KIND=REAL64), INTENT(IN) :: Depth
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: area, mflow, veloc
      INTEGER :: k
      !
      ! End of declarations
      !
      veloc = 0.0
      mflow = Aflow
      IF (Depth <= 0.01) THEN
         link_getvelocity = 0.0
         RETURN
      END IF
      IF (ARrlink(J)%datatype == E_CONDUIT) THEN
         k = ARrlink(J)%subindex
         IF (COnduit(k)%barrels > 0) mflow = mflow / COnduit(k)%barrels
         area = xsect_getaofy(ARrlink(J)%xsect, Depth)
         IF (area > FUDGE) veloc = mflow / area
      END IF
      link_getvelocity = REAL(veloc, KIND=KIND(link_getvelocity))
   END FUNCTION link_getvelocity


   !=============================================================================

   SUBROUTINE link_validate(J)
      !
      !  Input:   j = link index
      !  Output:  none
      !  Purpose: validates a link's properties.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      INTEGER :: n
      !
      ! End of declarations
      !

      IF (LInkoffsets == ELEV_OFFSET) CALL link_convertoffsets(J) !(5.0.012 - LR)
      SELECT CASE (ARrlink(J)%datatype)
      CASE (E_CONDUIT)
         CALL conduit_validate(J, ARrlink(J)%subindex) !break
      CASE (E_PUMP)
         !call pump_validate(j, arrLink(j)%subIndex)    !break
      CASE (E_ORIFICE)
         CALL orifice_validate(J, ARrlink(J)%subindex) !break ! xy
      CASE (E_WEIR)
         CALL weir_validate(J, ARrlink(J)%subindex) !break
      END SELECT

      !!  The following code segment was revised in release 5.0.019  !!          !(5.0.019 - LR)

      ! --- force max. depth of end nodes to be >= link crown height
      !     at non-storage nodes (except for bottom orifices)
      IF (ARrlink(J)%datatype/=E_ORIFICE .OR. ORifice(ARrlink(J)%subindex) &
            & %datatype/=BOTTOM_ORIFICE) THEN
         n = ARrlink(J)%node1
         IF (NOde(n)%datatype/=E_STORAGE) NOde(n)%fulldepth = max(NOde(n)%fulldepth, ARrlink(J) &
               & %offset1 + ARrlink(J)%xsect%yfull)
         n = ARrlink(J)%node2
         IF (NOde(n)%datatype/=E_STORAGE) NOde(n)%fulldepth = max(NOde(n)%fulldepth, ARrlink(J) &
               & %offset2 + ARrlink(J)%xsect%yfull)
      END IF
      !!  End of revisions  !!
   END SUBROUTINE link_validate


   !=============================================================================

   SUBROUTINE link_initstate(J)
      !
      !  Input:   j = link index
      !  Output:  none
      !  Purpose: initializes a link's state variables at start of simulation.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      INTEGER :: p
      !
      ! End of declarations
      !

      ! --- initialize hydraulic state
      ARrlink(J)%oldflow = ARrlink(J)%q0
      ARrlink(J)%newflow = ARrlink(J)%q0
      ARrlink(J)%olddepth = 0.0
      ARrlink(J)%newdepth = 0.0
      ARrlink(J)%oldvolume = 0.0
      ARrlink(J)%newvolume = 0.0
      ARrlink(J)%isclosed = .FALSE.
      ARrlink(J)%setting = 1.0 !(5.0.010 - LR)
      ARrlink(J)%targetsetting = 1.0 !(5.0.010 - LR)
      IF (ARrlink(J)%datatype == E_CONDUIT) CALL conduit_initstate(J, ARrlink(J)%subindex)
      !if ( arrLink(j)%datatype == E_PUMP    ) call pump_initState(j, arrLink(j)%subIndex)

      ! --- initialize water quality state
      DO p = 1, NObjects(E_POLLUT)
         ARrlink(J)%oldqual(p) = ARrlink(J)%qualinit
         ARrlink(J)%newqual(p) = ARrlink(J)%qualinit
      END DO
   END SUBROUTINE link_initstate


   !=============================================================================

   FUNCTION link_readxsectparams(Tok, Ntoks)
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: link_readxsectparams
      CHARACTER(*), DIMENSION(:), INTENT(IN) :: Tok
      INTEGER, INTENT(IN) :: Ntoks
      !
      ! End of declarations
      !
      !!
      !!  Input:   char* tok() = array of string tokens
      !!           ntoks = number of tokens
      !!  Output:  returns an error code
      !!  Purpose: reads a link's cross section parameters from a tokenized
      !!           line of input data.
      !!
      !    use headers
      !    use swmm5futil
      !    use modXsect
      !    implicit none
      !    integer, intent(in) :: ntoks
      !    character(*), dimension(:), intent(in) :: tok
      !
      !    integer ::    i, j, k
      !    real(kind=dpl) :: x(4)
      !
      !    ! --- get index of link
      !    if ( ntoks < 6 ) then
      !       link_readXsectParams = error_setInpError(ERR_ITEMS, '')
      !       return
      !    end if
      !    j = project_findObject(LINK, tok(1))
      !    if ( j < 0 ) then
      !       link_readXsectParams = error_setInpError(ERR_NAME, tok(1))
      !       return
      !    end if
      !
      !    ! --- get code of xsection shape
      !    k = findmatch(tok(2), XsectTypeWords)
      !    if ( k < 0 ) then
      !       link_readXsectParams = error_setInpError(ERR_KEYWORD, tok(2))
      !       return
      !    end if
      !
      !    ! --- assign default number of barrels to conduit
      !    if ( arrLink(j)%datatype == E_CONDUIT ) Conduit(arrLink(j)%subIndex)%barrels = 1
      !
      !    ! --- assume link is not a culvert                                        !(5.0.014 - LR)
      !    arrLink(j)%xsect%culvertCode = 0                                             !(5.0.014 -
      ! LR)
      !
      !    ! --- for irregular shape, find index of transect object
      !    if ( k == IRREGULAR ) then
      !        i = project_findObject(E_TRANSECT, tok(3))
      !        if ( i < 0 ) then
      !           link_readXsectParams = error_setInpError(ERR_NAME, tok(3))
      !           return
      !        end if
      !        arrLink(j)%xsect%datatype = k
      !        arrLink(j)%xsect%transect = i
      !    else
      !        ! --- parse max. depth & shape curve for a custom shape               !(5.0.010 - LR)
      !        if ( k == CUSTOM ) then                                                !(5.0.010 -
      ! LR)
      !            if ( abs(getDouble(tok(3), x(1)) - 0) < P_TINY .or. x(1) <= 0.0 ) then
      ! !(5.0.010 - LR)
      !               link_readXsectParams = error_setInpError(ERR_NUMBER, tok(2))
      ! !(5.0.010 - LR)
      !               return
      !            end if
      !            i = project_findObject(E_CURVE, tok(4))                             !(5.0.010 -
      ! LR)
      !            if ( i < 0 ) then
      !               link_readXsectParams = error_setInpError(ERR_NAME, tok(4))           !(5.0.010
      ! - LR)
      !               return
      !            end if
      !            arrLink(j)%xsect%datatype = k
      ! !(5.0.010 - LR)
      !            arrLink(j)%xsect%transect = i                                        !(5.0.010 -
      ! LR)
      !            arrLink(j)%xsect%yFull = x(1) / UCF(LENGTH)                          !(5.0.010 -
      ! LR)
      !        ! --- parse and save geometric parameters
      !        else
      !            do i = 3, 6                                          !(5.0.010 - LR)
      !               if ( abs(getDouble(tok(i), x(i-2)) - 0) < P_TINY ) then
      !                   link_readXsectParams = error_setInpError(ERR_NUMBER, tok(i))
      !                   return
      !               end if
      !            end do
      !        end if
      !        if ( .not. xsect_setParams(arrLink(j)%xsect, k, x, UCF(LENGTH)) ) then
      !            link_readXsectParams = error_setInpError(ERR_NUMBER, '')
      !            return
      !        end if
      !
      !        ! --- parse number of barrels if present
      !        if ( arrLink(j)%datatype == E_CONDUIT .and. ntoks >= 7 ) then
      !            i = atoi(tok(7))
      !            if ( i <= 0 ) then
      !               link_readXsectParams = error_setInpError(ERR_NUMBER, tok(7))
      !               return
      !            else
      !               Conduit(arrLink(j)%subIndex)%barrels = i !(char)i
      !            end if
      !        end if
      !
      !        ! --- parse culvert code if present                                   !(5.0.014 - LR)
      !        if ( arrLink(j)%datatype == E_CONDUIT .and. ntoks >= 8 ) then
      !            read(tok(8), '(i)') i !i = atoi(tok(8))
      !            if ( i < 0 ) then
      !               link_readXsectParams = error_setInpError(ERR_NUMBER, tok(8))
      !               return
      !            else
      !               arrLink(j)%xsect%culvertCode = i
      !            end if
      !        end if
      !    end if
      link_readxsectparams = 0
   END FUNCTION link_readxsectparams


   !=============================================================================
   !!  This function was re-named and re-written for release 5.0.014.  !!     !(5.0.014 - LR)
   FUNCTION link_setflapgate(J, N1, N2, Q)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           n1 = index of node on upstream end of link
      !           n2 = index of node on downstream end of link
      !           q = signed flow value (value and units don't matter)
      !  Output:  returns TRUE if there is reverse flow through a flap gate
      !           associated with the link.
      !  Purpose: based on the sign of the flow, determines if a flap gate
      !           associated with the link should close or not.
      !
      USE enums
      USE consts
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      LOGICAL :: link_setflapgate
      INTEGER, INTENT(IN) :: J
      INTEGER, INTENT(IN) :: N1
      INTEGER, INTENT(IN) :: N2
      REAL(KIND=REAL64), INTENT(IN) :: Q
      !
      ! Local variable declarations
      !
      INTEGER :: n
      !
      ! End of declarations
      !

      n = -1

      ! --- check for reverse flow through link's flap gate
      IF (ARrlink(J)%hasflapgate) THEN
         IF (Q * ARrlink(J)%direction < 0.0) THEN
            link_setflapgate = .TRUE.
            RETURN
         END IF
      END IF

      ! --- check for Outfall with flap gate node on inflow end of link
      IF (Q < 0.0) n = N2
      IF (Q > 0.0) n = N1
      IF (n >= 0 .AND. NOde(n)%datatype == E_OUTFALL .AND. OUtfall(NOde(n)%subindex)%hasflapgate) &
            & THEN
         link_setflapgate = .TRUE.
         RETURN
      END IF
      link_setflapgate = .FALSE.
   END FUNCTION link_setflapgate


   !=============================================================================

   FUNCTION link_getycrit(J, Q)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           q = link flow rate (cfs)
      !  Output:  returns critical depth (ft)
      !  Purpose: computes critical depth for given flow rate.
      !
      USE enums
      USE consts
      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: link_getycrit
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Q
      !
      ! End of declarations
      !
      !link_getYcrit = xsect_getYcrit(&arrLink(j)%xsect, q)
      link_getycrit = xsect_getycrit(ARrlink(J)%xsect, Q)
   END FUNCTION link_getycrit


   !=============================================================================

   FUNCTION link_getynorm(J, Q)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           q = link flow rate (cfs)
      !  Output:  returns normal depth (ft)
      !  Purpose: computes normal depth for given flow rate.
      !
      USE enums
      USE consts
      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: link_getynorm
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Q
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: a, mq, s, y
      INTEGER :: k
      !
      ! End of declarations
      !
      mq = Q

      IF (ARrlink(J)%datatype/=E_CONDUIT) THEN
         link_getynorm = 0.0
         RETURN
      END IF
      IF (ARrlink(J)%xsect%datatype == DUMMY) THEN
         link_getynorm = 0.0
         RETURN
      END IF
      mq = abs(mq)
      IF (mq <= 0.0) THEN
         link_getynorm = 0.0
         RETURN
      END IF
      k = ARrlink(J)%subindex
      IF (mq > COnduit(k)%qmax) THEN
         link_getynorm = REAL(ARrlink(J)%xsect%yfull, KIND=KIND(link_getynorm))
         RETURN
      END IF
      s = mq / COnduit(k)%beta
      a = xsect_getaofs(ARrlink(J)%xsect, s) !xsect_getAofS(&arrLink(j)%xsect, s)
      y = xsect_getyofa(ARrlink(J)%xsect, a) !xsect_getYofA(&arrLink(j)%xsect, a)
      link_getynorm = REAL(y, KIND=KIND(link_getynorm))
   END FUNCTION link_getynorm


   !=============================================================================

   SUBROUTINE link_setoutfalldepth(J)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !  Output:  none
      !  Purpose: sets depth at outfall node connected to link j.
      !
      USE enums
      USE consts
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      INTEGER :: k, n
      REAL(KIND=REAL64) :: q, ycrit, ynorm, z
      EXTERNAL node_setoutletdepth
      !
      ! End of declarations
      !
      ! conduit index
      ! outfall node index
      ! invert offset height (ft)
      ! flow rate (cfs)
      ! critical flow depth (ft)
      !real(kind=dpl) :: link_getYnorm, link_getYcrit

      ycrit = 0.0 ! normal flow depth (ft)
      ynorm = 0.0

      ! --- find which end node of link is an outfall
      IF (NOde(ARrlink(J)%node2)%datatype == E_OUTFALL) THEN
         n = ARrlink(J)%node2
         z = ARrlink(J)%offset2
      ELSE IF (NOde(ARrlink(J)%node1)%datatype == E_OUTFALL) THEN
         n = ARrlink(J)%node1
         z = ARrlink(J)%offset1
      ELSE
         RETURN
      END IF

      ! --- find both normal & critical depth for current flow
      IF (ARrlink(J)%datatype == E_CONDUIT) THEN
         k = ARrlink(J)%subindex
         q = abs(ARrlink(J)%newflow / COnduit(k)%barrels)
         ynorm = link_getynorm(J, q)
         ycrit = link_getycrit(J, q)
      END IF

      ! --- set new depth at node
      CALL node_setoutletdepth(n, ynorm, ycrit, z)
   END SUBROUTINE link_setoutfalldepth


   !=============================================================================

   SUBROUTINE link_setparams(J, Datatype, N1, N2, K, X, Qi)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL32, &
            REAL64
      !
      !  Input:   j   = arrLink index
      !           type = arrLink type code
      !           n1   = index of upstream node
      !           n2   = index of downstream node
      !           k    = index of arrLink's sub-type
      !           x    = array of parameter values
      !  Output:  none
      !  Purpose: sets parameters for a arrLink.
      !
      USE consts !, only : UCF
      USE enums
      USE headers
      USE swmm5futil
      USE modxsect
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      INTEGER, INTENT(IN) :: Datatype
      INTEGER, INTENT(IN) :: N1
      INTEGER, INTENT(IN) :: N2
      INTEGER, INTENT(IN) :: K
      REAL(KIND=REAL64), INTENT(IN), DIMENSION(:) :: X
      REAL(KIND=REAL32), INTENT(IN) :: Qi
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64), ALLOCATABLE, DIMENSION(:) :: lp
      LOGICAL :: lval
      !
      ! End of declarations
      !

      ARrlink(J)%node1 = INT(N1, KIND=KIND(ARrlink(J)%node1))
      ARrlink(J)%node2 = INT(N2, KIND=KIND(ARrlink(J)%node2))
      ARrlink(J)%Datatype = INT(Datatype, KIND=KIND(ARrlink(J)%Datatype))
      ARrlink(J)%subindex = INT(K, KIND=KIND(ARrlink(J)%subindex))
      ARrlink(J)%offset1 = 0.0
      ARrlink(J)%offset2 = 0.0
      ARrlink(J)%q0 = 0.0
      ARrlink(J)%qfull = 0.0
      ARrlink(J)%setting = 1.0
      ARrlink(J)%targetsetting = 1.0 !(5.0.010 - LR)
      ARrlink(J)%hasflapgate = .FALSE. !0
      ARrlink(J)%qlimit = 0.0 ! 0 means that no limit is defined
      ARrlink(J)%direction = 1
      ARrlink(J)%qualinit = Qi

      SELECT CASE (Datatype)
      CASE (E_CONDUIT)
         COnduit(K)%clength = X(1) / ucf(LENGTH)
         COnduit(K)%modlength = COnduit(K)%clength
         COnduit(K)%roughness = X(2)
         ARrlink(J)%offset1 = X(3) / ucf(LENGTH)
         ARrlink(J)%offset2 = X(4) / ucf(LENGTH)
         ARrlink(J)%q0 = X(5) / ucf(FLOW)
         ARrlink(J)%qlimit = X(6) / ucf(FLOW)
         !break

      CASE (E_PUMP)
         PUmp(K)%pumpcurve = INT(int(X(1)), KIND=KIND(PUmp(K)%pumpcurve))
         ARrlink(J)%hasflapgate = .FALSE.
         PUmp(K)%initsetting = X(2) !(5.0.010 - LR)
         PUmp(K)%yon = X(3) / ucf(LENGTH) !(5.0.012 - LR)
         PUmp(K)%yoff = X(4) / ucf(LENGTH) !(5.0.012 - LR)
         PUmp(K)%xmin = 0.0 !(5.0.014 - LR)
         PUmp(K)%xmax = 0.0 !(5.0.014 - LR)
         !break

      CASE (E_ORIFICE)
         ORifice(K)%Datatype = INT(int(X(1)), KIND=KIND(ORifice(K)%Datatype))
         ARrlink(J)%offset1 = X(2) / ucf(LENGTH)
         ARrlink(J)%offset2 = ARrlink(J)%offset1
         ORifice(K)%cdisch = X(3)

         !arrLink(j)%hasFlapGate  = (x(3) > 0.0) ? 1 : 0
         IF (X(4) > 0.0) THEN
            ARrlink(J)%hasflapgate = .TRUE.
         ELSE
            ARrlink(J)%hasflapgate = .FALSE.
         END IF

         ORifice(K)%orate = X(5) * 3600.0 !(5.0.010 - LR)
         !break

      CASE (E_WEIR)
         WEir(K)%Datatype = INT(int(X(1)), KIND=KIND(WEir(K)%Datatype))
         ARrlink(J)%offset1 = X(2) / ucf(LENGTH)
         ARrlink(J)%offset2 = ARrlink(J)%offset1
         WEir(K)%cdisch1 = X(3)
         !arrLink(j)%hasFlapGate  = (x(3) > 0.0) ? 1 : 0
         IF (X(4) > 0.0) THEN
            ARrlink(J)%hasflapgate = .TRUE.
         ELSE
            ARrlink(J)%hasflapgate = .FALSE.
         END IF
         WEir(K)%endcon = X(5)
         WEir(K)%cdisch2 = X(6)
         !break

      CASE (E_OUTLET)
         ARrlink(J)%offset1 = X(1) / ucf(LENGTH)
         ARrlink(J)%offset2 = ARrlink(J)%offset1
         OUtlet(K)%qcoeff = X(2)
         OUtlet(K)%qexpon = X(3)
         OUtlet(K)%qcurve = INT(int(X(4)), KIND=KIND(OUtlet(K)%qcurve))
         !arrLink(j)%hasFlapGate  = (x(4) > 0.0) ? 1 : 0
         IF (X(5) > 0.0) THEN
            ARrlink(J)%hasflapgate = .TRUE.
         ELSE
            ARrlink(J)%hasflapgate = .FALSE.
         END IF
         OUtlet(K)%curvetype = INT(int(X(6)), KIND=KIND(OUtlet(K)%curvetype))!(5.0.014 - LR)

         DEALLOCATE(lp)
         lval = xsect_setparams(ARrlink(J)%xsect, 0, lp, 0.0D00)
         !break

      END SELECT
   END SUBROUTINE link_setparams


   !=============================================================================

   !!  Function re-written to incorporate flap gate head loss.  !!            !(5.0.012 - LR)

   RECURSIVE FUNCTION orifice_getflow(J, K, Head, F, Hasflapgate) RESULT(q)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT8, &
            REAL64
      !
      !  Input:   j = link index
      !           k = orifice index
      !           head = head across orifice
      !           f = fraction of critical depth filled
      !           hasFlapGate = flap gate indicator
      !  Output:  returns flow through an orifice
      !  Purpose: computes flow through an orifice as a function of head.
      !
      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: q
      INTEGER, INTENT(IN) :: J
      INTEGER, INTENT(IN) :: K
      REAL(KIND=REAL64), INTENT(INOUT) :: Head
      REAL(KIND=REAL64), INTENT(INOUT) :: F
      LOGICAL(KIND=INT8), INTENT(IN) :: Hasflapgate
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: area, hloss, veloc, xmult
      !
      ! End of declarations
      !

      q = 0.0_REAL64
      !    ! --- case where orifice is closed
      IF (Head == 0.0 .OR. F <= 0.0) THEN !(5.0.013 - LR)

         ARrlink(J)%dqdh = 0.0
         ! xy return 0.0
         RETURN
         !
         !    ! --- case where inlet depth is below critical depth
         !    !     orifice behaves as a weir
      ELSE IF (F < 1.0) THEN

         !  q = Orifice(k)%cWeir * Power(f, 1.5)
         q = REAL(ORifice(K)%cweir * F**1.5, KIND=KIND(q))
         ARrlink(J)%dqdh = 1.5 * q / (F * ORifice(K)%hcrit)

         !
         !    ! --- case where normal orifice flow applies
      ELSE

         q = REAL(ORifice(K)%corif * sqrt(Head), KIND=KIND(q))
         ARrlink(J)%dqdh = q / (2.0 * Head)
      END IF
      !
      !    ! --- apply ARMCO adjustment for headloss from flap gate
      IF (Hasflapgate) THEN

         !      ! --- compute velocity for current orifice flow
         xmult = ARrlink(J)%setting * ARrlink(J)%xsect%yfull
         area = xsect_getaofy(ARrlink(J)%xsect, xmult)

         veloc = q / area

         ! --- compute head loss from gate
         hloss = (4.0 / GRAVITY) * veloc * veloc * exp(-1.15 * veloc / sqrt(Head))

         ! --- update head (for orifice flow)
         !     or critical depth fraction (for weir flow)
         IF (F < 1.0) THEN

            F = F - hloss / (ORifice(K)%hcrit)

            IF (F < 0.0) F = 0.0
         ELSE

            Head = Head - hloss
            IF (Head < 0.0) Head = 0.0

         END IF
         ! --- make recursive call to this function, with hasFlapGate
         !     set to false, to find flow values at adjusted head value
         !        q = orifice_getFlow(j, k, head, f, FALSE)
         !           call orifice_getFlow(j, k, head, f, hasFlapGate)
         q = orifice_getflow(J, K, Head, F, ARrlink(J)%Hasflapgate)
      END IF
   END FUNCTION orifice_getflow


   !=============================================================================

   !!  Function re-written to better handle bottom orifices.  !!              !(5.0.012 - LR)

   FUNCTION orifice_getinflow(J)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !  Output:  returns orifice flow rate (cfs)
      !  Purpose: finds the flow through an orifice.
      !
      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: orifice_getinflow
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dir, f, h1, h2, head, hmidpt, q, ratio, y1
      REAL(KIND=REAL64) :: hcrest = 0.0, hcrown = 0.0
      INTEGER :: k, n1, n2
      !
      ! End of declarations
      !

      ! --- get indexes of end nodes and link's orifice
      n1 = ARrlink(J)%node1 !(5.0.019 - LR)
      n2 = ARrlink(J)%node2
      k = ARrlink(J)%subindex

      ! --- find heads at upstream & downstream nodes
      IF (ROutemodel == DW) THEN
         h1 = NOde(n1)%newdepth + NOde(n1)%invertelev
         h2 = NOde(n2)%newdepth + NOde(n2)%invertelev
      ELSE
         h1 = NOde(n1)%newdepth + NOde(n1)%invertelev
         h2 = NOde(n1)%invertelev
      END IF
      !dir = (h1 >= h2) ? +1.0 : -1.0
      IF (h1 >= h2) THEN
         dir = 1.0
      ELSE
         dir = -1.0
      END IF

      ! --- exchange h1 and h2 for reverse flow
      y1 = NOde(n1)%newdepth
      IF (dir < 0.0) THEN
         head = h1
         h1 = h2
         h2 = head
         y1 = NOde(n2)%newdepth
      END IF

      ! --- orifice is a bottom orifice (oriented in horizontal plane)
      IF (ORifice(k)%datatype == BOTTOM_ORIFICE) THEN
         ! --- compute crest elevation
         hcrest = NOde(n1)%invertelev + ARrlink(J)%offset1

         ! --- compute head on orifice
         IF (h1 < hcrest) THEN
            head = 0.0
         ELSE IF (h2 > hcrest) THEN
            head = h1 - h2
         ELSE
            head = h1 - hcrest
         END IF

         ! --- find fraction of critical height for which weir flow occurs
         f = head / ORifice(k)%hcrit
         f = min(f, 1.0_REAL64)
         ! --- otherwise orifice is a side orifice (oriented in vertical plane)
      ELSE
         ! --- compute elevations of orifice crest and crown
         hcrest = NOde(n1)%invertelev + ARrlink(J)%offset1
         hcrown = hcrest + ARrlink(J)%xsect%yfull * ARrlink(J)%setting
         hmidpt = (hcrest + hcrown) / 2.0

         ! --- compute degree of inlet submergence
         IF (h1 < hcrown .AND. hcrown > hcrest) THEN
            f = (h1 - hcrest) / (hcrown - hcrest)
         ELSE
            f = 1.0
         END IF

         ! --- compute head on orifice
         IF (f < 1.0) THEN
            head = h1 - hcrest
         ELSE IF (h2 < hmidpt) THEN
            head = h1 - hmidpt
         ELSE
            head = h1 - h2
         END IF
      END IF

      ! --- return if head is negligible or flap gate closed
      IF (head <= FUDGE .OR. y1 <= FUDGE .OR. link_setflapgate(J, n1, n2, dir)) THEN
         !(5.0.014 - LR)
         ARrlink(J)%newdepth = 0.0
         ARrlink(J)%flowclass = DRY
         ORifice(k)%surfarea = FUDGE * ORifice(k)%LENGTH
         ARrlink(J)%dqdh = 0.0
         orifice_getinflow = 0.0
         RETURN
      END IF

      ! --- determine flow class
      ARrlink(J)%flowclass = SUBCRITICAL
      IF (hcrest > h2) THEN
         IF (dir == 1.0) THEN
            ARrlink(J)%flowclass = DN_CRITICAL
         ELSE
            ARrlink(J)%flowclass = UP_CRITICAL
         END IF
      END IF

      ! --- compute flow depth and surface area
      y1 = ARrlink(J)%xsect%yfull * ARrlink(J)%setting
      IF (ORifice(k)%datatype == SIDE_ORIFICE) THEN
         ARrlink(J)%newdepth = y1 * f
         ORifice(k)%surfarea = xsect_getwofy(ARrlink(J)%xsect, ARrlink(J)%newdepth) * ORifice(k) &
               & %LENGTH
      ELSE
         ARrlink(J)%newdepth = y1
         ORifice(k)%surfarea = xsect_getaofy(ARrlink(J)%xsect, y1)
      END IF

      !!  Following segment modified for release 5.0.019.  !!                    !(5.0.019 - LR)
      ! --- find flow through the orifice
      q = dir * orifice_getflow(J, k, head, f, ARrlink(J)%hasflapgate)

      ! --- apply Villemonte eqn. to correct for submergence
      IF (f < 1.0 .AND. h2 > hcrest) THEN
         ratio = (h2 - hcrest) / (h1 - hcrest)
         q = q * ((1.0 - (ratio**1.5))**0.385)
      END IF
      orifice_getinflow = REAL(q, KIND=KIND(orifice_getinflow))
   END FUNCTION orifice_getinflow


   !=============================================================================

   !!  New function added for orifice acting as weir.  !!                     !(5.0.012 - LR)

   FUNCTION orifice_getweircoeff(J, K, H)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           k = orifice index
      !           h = height of orifice opening (ft)
      !  Output:  returns a discharge coefficient (ft^1/2)
      !  Purpose: computes the discharge coefficient for an orifice
      !           at the critical depth where weir flow begins.
      !

      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: orifice_getweircoeff
      INTEGER, INTENT(IN) :: J
      INTEGER, INTENT(IN) :: K
      REAL(KIND=REAL64), INTENT(IN) :: H
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: aoverl, hm, w
      !
      ! End of declarations
      !
      hm = H

      ! --- this is for bottom orifices
      IF (ORifice(K)%datatype == BOTTOM_ORIFICE) THEN
         ! --- find critical height above opening where orifice flow
         !     turns into weir flow. It equals (Co/Cw)*(Area/Length)
         !     where Co is the orifice coeff., Cw is the weir coeff/sqrt(2g),
         !     Area is the area of the opening, and Length = circumference
         !     of the opening. For a basic sharp crested weir, Cw = 0.414.
         IF (ARrlink(J)%xsect%datatype == CIRCULAR) THEN
            aoverl = hm / 4.0
         ELSE
            w = ARrlink(J)%xsect%wmax
            aoverl = (hm * w) / (2.0 * (hm + w))
         END IF
         hm = ORifice(K)%cdisch / 0.414 * aoverl
         ORifice(K)%hcrit = hm
         ! --- this is for side orifices
      ELSE
         ! --- critical height is simply height of opening
         ORifice(K)%hcrit = hm

         ! --- head on orifice is distance to center line
         hm = hm / 2.0
      END IF

      ! --- return a coefficient for the critical depth
      orifice_getweircoeff = REAL(ORifice(K)%cdisch * sqrt(hm), KIND=KIND(orifice_getweircoeff))
   END FUNCTION orifice_getweircoeff


   !=============================================================================

   SUBROUTINE orifice_setsetting(J, Tstep) !(5.0.010 - LR)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !                                                                             !(5.0.010 - LR)
      !  Input:   j = link index                                                    !(5.0.010 - LR)
      !           tstep = time step over which setting is adjusted (sec)            !(5.0.010 - LR)
      !  Output:  none                                                              !(5.0.010 - LR)
      !  Purpose: updates an orifice's setting as a result of a control action.     !(5.0.010 - LR)
      !                                                                             !(5.0.010 - LR)
      USE headers
      USE modxsect
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Tstep
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: delta, f, h, step
      INTEGER :: k
      !
      ! End of declarations
      !

      !(5.0.010 - LR)
      !(5.0.010 - LR)
      k = ARrlink(J)%subindex
      !(5.0.012 - LR)
      ! --- case where adjustment rate is instantaneous                         !(5.0.010 - LR)
      IF (ORifice(k)%orate == 0.0 .OR. Tstep == 0.0) THEN !(5.0.013 - LR)
         ARrlink(J)%setting = ARrlink(J)%targetsetting !(5.0.013 - LR)
         ! --- case where orifice setting depends on time step                     !(5.0.010 - LR)
      ELSE !(5.0.010 - LR)
         delta = ARrlink(J)%targetsetting - ARrlink(J)%setting !(5.0.010 - LR)
         step = Tstep / ORifice(k)%orate !(5.0.010 - LR)
         IF (step + 0.001 >= abs(delta)) THEN !(5.0.010 - LR)
            ARrlink(J)%setting = ARrlink(J)%targetsetting !(5.0.010 - LR)
         ELSE
            ARrlink(J)%setting = ARrlink(J)%setting + sgn(delta) * step !(5.0.010 - LR)
         END IF
      END IF

      ! --- find effective orifice discharge coeff.                             !(5.0.012 - LR)
      h = ARrlink(J)%setting * ARrlink(J)%xsect%yfull !(5.0.012 - LR)
      f = xsect_getaofy(ARrlink(J)%xsect, h) * sqrt(2.0 * GRAVITY) !(5.0.012 - LR)
      ORifice(k)%corif = ORifice(k)%cdisch * f !(5.0.012 - LR)

      ! --- find equiv. discharge coeff. for when weir flow occurs              !(5.0.012 - LR)
      ORifice(k)%cweir = orifice_getweircoeff(J, k, h) * f !(5.0.012 - LR)
   END SUBROUTINE orifice_setsetting


   SUBROUTINE weir_setsetting(J) !(5.0.010 - LR)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            INT8, &
            REAL64
      !                                                                             !(5.0.010 - LR)
      !  Input:   j = link index                                                    !(5.0.010 - LR)
      !           tstep = time step over which setting is adjusted (sec)            !(5.0.010 - LR)
      !  Output:  none                                                              !(5.0.010 - LR)
      !  Purpose: updates an orifice's setting as a result of a control action.     !(5.0.010 - LR)
      !                                                                             !(5.0.010 - LR)
      USE headers
      USE modxsect
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dire2, h, q, q1, q2
      INTEGER(KIND=INT16) :: k
      LOGICAL(KIND=INT8) :: noflapgate2 = .FALSE.
      !
      ! End of declarations
      !

      !(5.0.010 - LR)
      !(5.0.010 - LR)

      dire2 = 1.0 !(5.0.012 - LR)
      k = ARrlink(J)%subindex
      ! noFlapGate2 = 0

      !weir_getFlow(j, k, head, 1.0, FALSE, &q1, &q2);                            //(5.0.012 - LR)

      ARrlink(J)%setting = ARrlink(J)%targetsetting
      IF (ARrlink(J)%setting == 0.0) THEN
         WEir(k)%csurcharge = 0.0

      ELSE !(5.0.010 - LR)
         h = ARrlink(J)%setting * ARrlink(J)%xsect%yfull
         CALL weir_getflow(J, k, h, dire2, noflapgate2, q1, q2)
         q = q1 + q2 !(5.0.010 - LR)
         h = h / 2.0
         WEir(k)%csurcharge = q / (sqrt(h))
      END IF

   END SUBROUTINE weir_setsetting


   !=============================================================================

   FUNCTION outlet_getflow(K, Head)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   k    = outlet index
      !           head = head across outlet (ft)
      !  Output:  returns outlet flow rate (cfs)
      !  Purpose: computes flow rate through an outlet given head.
      !
      !
      ! Function and Dummy argument declarations
      !
      REAL :: outlet_getflow
      INTEGER, INTENT(IN) :: K
      REAL(KIND=REAL64), INTENT(IN) :: Head
      !
      ! End of declarations
      !

      !    ! --- convert head to original units
      !    h = head * UCF(LENGTH)
      !
      !    ! --- look-up flow in rating curve table if provided
      !    m = Outlet(k)%qCurve
      !    if ( m >= 0 ) then
      !       outlet_getFlow = table_lookup(Curve(m), h) / UCF(FLOW)
      !    ! --- otherwise use function to find flow
      !    else
      !       outlet_getFlow = Outlet(k)%qCoeff * (h ** Outlet(k)%qExpon) / UCF(FLOW)
      !    end if
   END FUNCTION outlet_getflow


   !=============================================================================

   FUNCTION outlet_getinflow(J)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !  Output:  outlet flow rate (cfs)
      !  Purpose: finds the flow through an outlet.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: outlet_getinflow
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dir, h1, h2, hcrest, head, y1
      INTEGER :: k, n1, n2
      !
      ! End of declarations
      !

      ! --- get indexes of end nodes
      n1 = ARrlink(J)%node1
      n2 = ARrlink(J)%node2
      k = ARrlink(J)%subindex

      ! --- find heads at upstream & downstream nodes
      IF (ROutemodel == DW) THEN
         h1 = NOde(n1)%newdepth + NOde(n1)%invertelev
         h2 = NOde(n2)%newdepth + NOde(n2)%invertelev
      ELSE
         h1 = NOde(n1)%newdepth + NOde(n1)%invertelev
         h2 = NOde(n1)%invertelev
      END IF
      !dir = (h1 >= h2) ? +1.0 : -1.0
      IF (h1 >= h2) THEN
         dir = 1.0
      ELSE
         dir = -1.0
      END IF

      ! --- exchange h1 and h2 for reverse flow
      y1 = NOde(n1)%newdepth
      IF (dir < 0.0) THEN
         h1 = h2
         y1 = NOde(n2)%newdepth
      END IF

      ! --- for a NODE_DEPTH rating curve the effective head across the
      !     outlet is the depth above the crest elev. while for a NODE_HEAD
      !     curve it is the difference between upstream & downstream heads
      hcrest = NOde(n1)%invertelev + ARrlink(J)%offset1 !(5.0.012 - LR)
      IF (OUtlet(k)%curvetype == NODE_HEAD .AND. ROutemodel == DW) THEN !(5.0.014 - LR)
         head = h1 - max(h2, hcrest) !(5.0.014 - LR)
      ELSE
         head = h1 - hcrest !(5.0.014 - LR)
      END IF

      ! --- no flow if either no effective head difference,
      !     no upstream water available, or closed flap gate
      IF (head <= FUDGE .OR. y1 <= FUDGE .OR. link_setflapgate(J, n1, n2, dir)) THEN
         !(5.0.014 - LR)
         ARrlink(J)%newdepth = 0.0
         ARrlink(J)%flowclass = DRY
         outlet_getinflow = 0.0
         RETURN
      END IF

      ! --- otherwise use rating curve to compute flow
      ARrlink(J)%newdepth = head
      ARrlink(J)%flowclass = SUBCRITICAL
      outlet_getinflow = REAL(dir * ARrlink(J)%setting * outlet_getflow(k, head), KIND=KIND(&
            outlet_getinflow))
   END FUNCTION outlet_getinflow


   !=============================================================================

   SUBROUTINE link_setoldhydstate(J)
      !
      !  Input:   j = link index
      !  Output:  none
      !  Purpose: replaces link's old hydraulic state values with current ones.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      INTEGER :: k
      !
      ! End of declarations
      !
      ARrlink(J)%olddepth = ARrlink(J)%newdepth
      ARrlink(J)%oldflow = ARrlink(J)%newflow
      ARrlink(J)%oldvolume = ARrlink(J)%newvolume
      IF (ARrlink(J)%datatype == E_CONDUIT) THEN
         k = ARrlink(J)%subindex
         COnduit(k)%q1old = COnduit(k)%q1
         COnduit(k)%q2old = COnduit(k)%q2
      END IF
   END SUBROUTINE link_setoldhydstate


   !=============================================================================

   !=============================================================================
   SUBROUTINE link_setoldqualstate(J)
      !
      !  Input:   j = link index
      !  Output:  none
      !  Purpose: replaces link's old water quality state values with current ones.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      INTEGER :: p
      !
      ! End of declarations
      !
      DO p = 1, NObjects(E_POLLUT)
         ARrlink(J)%oldqual(p) = ARrlink(J)%newqual(p)
         ARrlink(J)%newqual(p) = 0.0
      END DO
   END SUBROUTINE link_setoldqualstate


   !=============================================================================

   SUBROUTINE link_setsetting(J, Tstep) !(5.0.010 - LR)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !                                                                             !(5.0.010 - LR)
      !  Input:   j = link index                                                    !(5.0.010 - LR)
      !           tstep = time step over which setting is adjusted                  !(5.0.010 - LR)
      !  Output:  none                                                              !(5.0.010 - LR)
      !  Purpose: updates a link's setting as a result of a control action.         !(5.0.010 - LR)
      !                                                                             !(5.0.010 - LR)
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Tstep
      !
      ! End of declarations
      !

      SELECT CASE (ARrlink(J)%datatype) !(5.0.010 - LR)
      CASE (E_PUMP)
         ARrlink(J)%setting = ARrlink(J)%targetsetting !(5.0.010 - LR)
      CASE (E_ORIFICE)
         CALL orifice_setsetting(J, Tstep) !(5.0.011 - LR)
      CASE (E_WEIR)
         CALL weir_setsetting(J) !(5.0.011 - LR)
      CASE DEFAULT
         ARrlink(J)%setting = ARrlink(J)%targetsetting !(5.0.011 - LR)
      END SELECT !(5.0.010 - LR)
   END SUBROUTINE link_setsetting


   !=============================================================================

   SUBROUTINE link_settargetsetting(J) !(5.0.010 - LR)
      !                                                                             !(5.0.010 - LR)
      !  Input:   j = link index                                                    !(5.0.010 - LR)
      !  Output:  none                                                              !(5.0.010 - LR)
      !  Purpose: updates a link's target setting.                                  !(5.0.010 - LR)
      !                                                                             !(5.0.010 - LR)
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      INTEGER :: k, n1
      !
      ! End of declarations
      !
      !(5.0.010 - LR)
      !(5.0.010 - LR)
      IF (ARrlink(J)%datatype == E_PUMP) THEN !(5.0.010 - LR)
         k = ARrlink(J)%subindex !(5.0.010 - LR)
         n1 = ARrlink(J)%node1 !(5.0.010 - LR)
         ARrlink(J)%targetsetting = ARrlink(J)%setting !(5.0.010 - LR)
         ! !(5.0.010 - LR)
         ! !(5.0.010 - LR)
         IF (PUmp(k)%yoff > 0.0 .AND. ARrlink(J)%setting > 0.0 .AND. NOde(n1)%newdepth < PUmp(k)% &
               yoff) THEN
            ARrlink(J)%targetsetting = 0.0
         END IF !(5.0.010 - LR)
         ! !(5.0.010 - LR)
         ! !(5.0.010 - LR)
         IF (PUmp(k)%yon > 0.0 .AND. ARrlink(J)%setting == 0.0 .AND. NOde(n1)%newdepth > PUmp(k)% &
               yon) THEN
            ARrlink(J)%targetsetting = 1.0
         END IF !(5.0.010 - LR)
      END IF !(5.0.010 - LR)
   END SUBROUTINE link_settargetsetting


   !=============================================================================

   FUNCTION weir_getdqdh(K, Dir, H, Q1, Q2)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            REAL64
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: weir_getdqdh
      INTEGER(KIND=INT16), INTENT(IN) :: K
      REAL(KIND=REAL64), INTENT(IN) :: Dir
      REAL(KIND=REAL64), INTENT(IN) :: H
      REAL(KIND=REAL64), INTENT(IN) :: Q1
      REAL(KIND=REAL64), INTENT(IN) :: Q2
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: q1h, q2h
      !
      ! End of declarations
      !

      IF (abs(H) < FUDGE) THEN
         weir_getdqdh = 0.0
         RETURN
      END IF
      q1h = abs(Q1 / H)
      q2h = abs(Q2 / H)

      SELECT CASE (WEir(K)%datatype)
      CASE (TRANSVERSE_WEIR)
         weir_getdqdh = REAL(1.5 * q1h, KIND=KIND(weir_getdqdh))
         RETURN

      CASE (SIDEFLOW_WEIR)
         ! --- weir behaves as a transverse weir under reverse flow
         IF (Dir < 0.0) THEN
            weir_getdqdh = REAL(1.5 * q1h, KIND=KIND(weir_getdqdh))
         ELSE
            weir_getdqdh = REAL(5.0 / 3.0 * q1h, KIND=KIND(weir_getdqdh))
         END IF
         RETURN

      CASE (VNOTCH_WEIR)
         IF (abs(q2h - 0.0) < P_TINY) THEN
            weir_getdqdh = REAL(2.5 * q1h, KIND=KIND(weir_getdqdh))! Fully open                     !(5.0.011 - LR)
         ELSE
            weir_getdqdh = REAL(1.5 * q1h + 2.5 * q2h, KIND=KIND(weir_getdqdh))! Partly open                    !(5.0.011 - LR)
         END IF
         RETURN
      CASE (TRAPEZOIDAL_WEIR)
         weir_getdqdh = REAL(1.5 * q1h + 2.5 * q2h, KIND=KIND(weir_getdqdh))
         RETURN
      END SELECT
      weir_getdqdh = 0.0
   END FUNCTION weir_getdqdh


   !=============================================================================

   RECURSIVE SUBROUTINE weir_getflow(J, K, Head, Dir, Hasflapgate, Q1, Q2)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            INT8, &
            REAL64
      !
      !  Input:   j    = link index
      !           k    = weir index
      !           head = head across weir (ft)
      !           dir  = flow direction indicator
      !           hasFlapGate = flap gate indicator
      !  Output:  q1 = flow through central portion of weir (cfs)
      !           q2 = flow through end sections of weir (cfs)
      !  Purpose: computes flow over weir given head.
      !
      USE headers
      USE swmm5futil
      USE modxsect
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      INTEGER(KIND=INT16), INTENT(IN) :: K
      REAL(KIND=REAL64), INTENT(IN) :: Head
      REAL(KIND=REAL64), INTENT(IN) :: Dir
      LOGICAL(KIND=INT8), INTENT(IN) :: Hasflapgate
      REAL(KIND=REAL64), INTENT(INOUT) :: Q1
      REAL(KIND=REAL64), INTENT(INOUT) :: Q2
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: area, h, hloss, mhead, mlength, veloc, y
      LOGICAL(KIND=INT8) :: lhasflapgate
      INTEGER :: wtype
      !
      ! End of declarations
      !
      mhead = Head !(5.0.011 - LR)

      ! --- q1 = flow through central portion of weir,
      !     q2 = flow through end sections of trapezoidal weir
      Q1 = 0.0
      Q2 = 0.0
      ARrlink(J)%dqdh = 0.0 !(5.0.012 - LR)
      IF (mhead <= 0.0) RETURN !(5.0.012 - LR)

      ! --- convert weir mlength & mhead to original units
      mlength = ARrlink(J)%xsect%wmax * ucf(LENGTH)
      h = mhead * ucf(LENGTH)

      ! --- reduce mlength when end contractions present
      mlength = mlength - 0.1 * WEir(K)%endcon * h
      mlength = max(mlength, 0.0_REAL64)

      ! --- use appropriate formula for weir flow
      wtype = WEir(K)%datatype !(5.0.011 - LR)
      ! !(5.0.011 - LR)
      IF (wtype == VNOTCH_WEIR .AND. ARrlink(J)%setting < 1.0) wtype = TRAPEZOIDAL_WEIR
      !(5.0.011 - LR)
      SELECT CASE (wtype) !(5.0.011 - LR)
      CASE (TRANSVERSE_WEIR)
         Q1 = WEir(K)%cdisch1 * mlength * (h**1.5)

      CASE (SIDEFLOW_WEIR)
         ! --- weir behaves as a transverse weir under reverse flow
         IF (Dir < 0.0) THEN
            Q1 = WEir(K)%cdisch1 * mlength * (h**1.5)
         ELSE
            Q1 = WEir(K)%cdisch1 * mlength * (h**(5.0 / 3.0))
         END IF

      CASE (VNOTCH_WEIR)
         Q1 = WEir(K)%cdisch1 * WEir(K)%SLOPE * (h**2.5)

      CASE (TRAPEZOIDAL_WEIR)
         y = (1.0 - ARrlink(J)%setting) * ARrlink(J)%xsect%yfull
         mlength = xsect_getwofy(ARrlink(J)%xsect, y) * ucf(LENGTH)
         mlength = mlength - 0.1 * WEir(K)%endcon * h !(5.0.010 - LR)
         mlength = max(mlength, 0.0_REAL64) !(5.0.010 - LR)
         Q1 = WEir(K)%cdisch1 * mlength * (h**1.5)
         Q2 = WEir(K)%cdisch2 * WEir(K)%SLOPE * (h**2.5)
      END SELECT

      ! --- convert CMS flows to CFS
      IF (UNitsystem == SI) THEN
         Q1 = Q1 / M3PERFT3
         Q2 = Q2 / M3PERFT3
      END IF

      ! --- apply ARMCO adjustment for headloss from flap gate
      IF (Hasflapgate) THEN
         ! --- compute flow area & velocity for current weir flow
         area = weir_getopenarea(J, mhead) !(5.0.012 - LR)
         veloc = (Q1 + Q2) / area

         ! --- compute headloss and subtract from original mhead
         hloss = (4.0 / GRAVITY) * veloc * veloc * exp(-1.15 * veloc / sqrt(mhead))
         mhead = mhead - hloss
         IF (mhead < 0.0) mhead = 0.0

         ! --- make recursive call to this function, with hasFlapGate
         !     set to false, to find flow values at adjusted mhead value
         lhasflapgate = .FALSE.
         CALL weir_getflow(J, K, mhead, Dir, lhasflapgate, Q1, Q2)
      END IF
      ARrlink(J)%dqdh = weir_getdqdh(K, Dir, mhead, Q1, Q2) !(5.0.012 - LR)
   END SUBROUTINE weir_getflow


   !=============================================================================

   FUNCTION weir_getinflow(J)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT16, &
            REAL64
      !
      !  Input:   j = link index
      !  Output:  returns weir flow rate (cfs)
      !  Purpose: finds the flow over a weir.
      !
      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: weir_getinflow
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dir, h1, h2, hcrest, hcrown, head, q1, q2, ratio, y
      INTEGER(KIND=INT16) :: k
      INTEGER :: n1, n2
      REAL(KIND=REAL64), DIMENSION(4) :: weirpower = [1.5, 5.0 / 3.0, 2.5, 1.5]
      !
      ! End of declarations
      !
      ! index of upstream node
      ! index of downstream node
      ! index of weir
      ! flow through central part of weir (cfs)
      ! flow through end sections of weir (cfs)
      ! head on weir (ft)
      ! upstrm nodal head (ft)
      ! downstrm nodal head (ft)
      ! head at weir crest (ft)
      ! head at weir crown (ft)
      ! water depth in weir (ft)
      ! direction multiplier
      ! ! transverse weir
      ! ! side flow weir
      ! ! v-notch weir

      n1 = ARrlink(J)%node1
      ! trapezoidal weir
      n2 = ARrlink(J)%node2
      k = ARrlink(J)%subindex
      IF (ROutemodel == DW) THEN
         h1 = NOde(n1)%newdepth + NOde(n1)%invertelev
         h2 = NOde(n2)%newdepth + NOde(n2)%invertelev
      ELSE
         h1 = NOde(n1)%newdepth + NOde(n1)%invertelev
         h2 = NOde(n1)%invertelev
      END IF
      !dir = (h1 > h2) ? +1.0 : -1.0
      IF (h1 > h2) THEN
         dir = 1.0
      ELSE
         dir = -1.0
      END IF

      ! --- exchange h1 and h2 for reverse flow
      IF (dir < 0.0) THEN
         head = h1
         h1 = h2
         h2 = head
      END IF

      ! --- find head of weir's crest and crown
      hcrest = NOde(n1)%invertelev + ARrlink(J)%offset1 !(5.0.012 - LR)
      hcrown = hcrest + ARrlink(J)%xsect%yfull

      ! --- adjust crest ht. for partially open weir
      hcrest = hcrest + (1.0 - ARrlink(J)%setting) * ARrlink(J)%xsect%yfull

      ! --- compute head relative to weir crest
      head = h1 - hcrest

      ! --- return if head is negligible or flap gate closed
      ARrlink(J)%dqdh = 0.0
      IF (head <= FUDGE .OR. hcrest >= hcrown .OR. link_setflapgate(J, n1, n2, dir)) THEN !(5.0.014 - LR)
         ARrlink(J)%newdepth = 0.0
         ARrlink(J)%flowclass = DRY
         weir_getinflow = 0.0
         RETURN
      END IF

      ! --- determine flow class
      ARrlink(J)%flowclass = SUBCRITICAL
      IF (hcrest > h2) THEN
         IF (dir == 1.0) THEN
            ARrlink(J)%flowclass = DN_CRITICAL
         ELSE
            ARrlink(J)%flowclass = UP_CRITICAL
         END IF
      END IF

      ! --- compute new equivalent surface area
      y = ARrlink(J)%xsect%yfull - (hcrown - min(h1, hcrown))
      WEir(k)%surfarea = xsect_getwofy(ARrlink(J)%xsect, y) * WEir(k)%LENGTH

      ! --- if under surcharge condition then use equiv. orifice eqn.
      IF (h1 >= hcrown) THEN
         y = (hcrest + hcrown) / 2.0 !(5.0.010 - LR)
         IF (h2 < y) THEN
            head = h1 - y !(5.0.010 - LR)
         ELSE
            head = h1 - h2 !(5.0.010 - LR)
         END IF
         y = hcrown - hcrest !(5.0.012 - LR)
         q1 = weir_getorificeflow(J, head, y, WEir(k)%csurcharge) !(5.0.012 - LR)
         ARrlink(J)%newdepth = y !(5.0.012 - LR)
         weir_getinflow = REAL(dir * q1, KIND=KIND(weir_getinflow))
         RETURN
      END IF

      ! --- otherwise use weir eqn. to find flows through central (q1)
      !     and end sections (q2) of weir, q1 and q2 are inout
      CALL weir_getflow(J, k, head, dir, ARrlink(J)%hasflapgate, q1, q2) !(5.0.012 - LR)

      ! --- apply Villemonte eqn. to correct for submergence
      IF (h2 > hcrest) THEN
         ratio = (h2 - hcrest) / (h1 - hcrest)
         q1 = q1 * ((1.0 - (ratio**weirpower(WEir(k)%datatype)))**0.385)
         IF (q2 > 0.0) q2 = q2 * ((1.0 - (ratio**weirpower(VNOTCH_WEIR)))**0.385)
      END IF

      ! --- return total flow through weir
      ARrlink(J)%newdepth = h1 - hcrest !(5.0.011 - LR)
      weir_getinflow = REAL(dir * (q1 + q2), KIND=KIND(weir_getinflow))
   END FUNCTION weir_getinflow


   !=============================================================================

   !!  New function added to compute flow thru surcharged weir. !!            !(5.0.012 - LR)

   FUNCTION weir_getorificeflow(J, Head, Y, Corif)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           head = head across weir (ft)
      !           y = height of upstream water level above weir crest (ft)
      !           cOrif = orifice flow coefficient
      !  Output:  returns flow through weir
      !  Purpose: finds flow through a surcharged weir using the orifice equation.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: weir_getorificeflow
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Head
      REAL(KIND=REAL64), INTENT(IN) :: Y
      REAL(KIND=REAL64), INTENT(IN) :: Corif
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: a, hloss, mhead, q, v
      !
      ! End of declarations
      !

      mhead = Head

      ! --- evaluate the orifice flow equation
      q = Corif * sqrt(mhead)

      ! --- apply Armco adjustment if weir has a flap gate
      IF (ARrlink(J)%hasflapgate) THEN
         a = weir_getopenarea(J, Y)
         IF (a > 0.0) THEN
            v = q / a
            hloss = (4.0 / GRAVITY) * v * v * exp(-1.15 * v / sqrt(Y))
            mhead = mhead - hloss
            mhead = max(mhead, 0.0_REAL64)
            q = Corif * sqrt(mhead)
         END IF
      END IF
      IF (mhead > 0.0) THEN
         ARrlink(J)%dqdh = q / (2.0 * mhead)
      ELSE
         ARrlink(J)%dqdh = 0.0
      END IF
      weir_getorificeflow = REAL(q, KIND=KIND(weir_getorificeflow))
   END FUNCTION weir_getorificeflow


   !=============================================================================

   !!  Function generalized to apply to all water depths.  !!                 !(5.0.012 - LR)

   FUNCTION weir_getopenarea(J, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           y = depth of water above weir crest (ft)
      !  Output:  returns area between weir crest and y (ft2)
      !  Purpose: finds flow area through a weir.
      !
      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: weir_getopenarea
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: lval, z
      !
      ! End of declarations
      !

      ! --- find offset of weir crest due to control setting
      z = (1.0 - ARrlink(J)%setting) * ARrlink(J)%xsect%yfull

      ! --- return difference between area of offset + water depth
      !     and area of just the offset
      lval = xsect_getaofy(ARrlink(J)%xsect, z + Y) - xsect_getaofy(ARrlink(J)%xsect, z)
      weir_getopenarea = REAL(lval, KIND=KIND(weir_getopenarea))
   END FUNCTION weir_getopenarea
END MODULE modlink
