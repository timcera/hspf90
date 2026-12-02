!=============================================================================
MODULE modrouting
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   REAL(KIND=REAL64), PARAMETER :: LATERAL_FLOW_TOL = 0.5, FLOW_ERR_TOL = 0.05
   !
   ! Local variable declarations
   !
   LOGICAL :: insteadystate
   INTEGER, ALLOCATABLE, DIMENSION(:) :: sortedlinks
   !
   ! End of declarations
   !

   !-----------------------------------------------------------------------------
   !     Constants
   !-----------------------------------------------------------------------------
   ! for steady state (cfs)         !(5.0.012 - LR)

   !-----------------------------------------------------------------------------
   ! Shared variables
   !-----------------------------------------------------------------------------

CONTAINS ! for steady state               !(5.0.012 - LR)

   !=============================================================================

   SUBROUTINE removestoragelosses()
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      USE headers
      USE modmassbal
      !
      ! Local variable declarations
      !
      INTEGER :: i, j, p
      REAL(KIND=REAL64) :: losses, vratio
      !
      ! End of declarations
      !
      !
      !  Input:   routingStep = routing time step (sec)
      !  Output:  none
      !  Purpose: adds mass lost from storage nodes to evaporation & infiltration
      !           over current time step to overall mass balance.
      !
      losses = 0.0

      ! --- check each storage node
      DO i = 1, NObjects(E_NODE)
         IF (NOde(i)%datatype == E_STORAGE) THEN
            ! --- update total system storage losses
            losses = losses + STorage(NOde(i)%subindex)%losses

            ! --- adjust storage concentrations for any evaporation loss
            IF (NObjects(E_POLLUT) > 0 .AND. NOde(i)%newvolume > FUDGE) THEN
               j = NOde(i)%subindex
               vratio = 1.0 + (STorage(j)%evaploss / NOde(i)%newvolume)
               DO p = 1, NObjects(E_POLLUT)
                  NOde(i)%newqual(p) = NOde(i)%newqual(p) * vratio
               END DO
            END IF
         END IF
      END DO
      CALL massbal_addnodelosses(losses)
   END SUBROUTINE removestoragelosses


   SUBROUTINE removeoutflows()
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: finds flows that leave the system and adds these to mass
      !           balance totals.
      !
      USE headers
      USE modmassbal
      !
      ! Local variable declarations
      !
      INTEGER :: i, isflooded, p
      REAL(KIND=REAL64), EXTERNAL :: node_getsystemoutflow
      REAL(KIND=REAL64) :: q, w
      !
      ! End of declarations
      !

      DO i = 1, NObjects(E_NODE)
         ! --- determine flows leaving the system
         q = node_getsystemoutflow(i, isflooded)
         IF (q/=0.0) THEN
            CALL massbal_addoutflowflow(q, isflooded)
            DO p = 1, NObjects(E_POLLUT)
               w = q * NOde(i)%newqual(p)
               CALL massbal_addoutflowqual(p, w, isflooded)
            END DO
         END IF
      END DO
   END SUBROUTINE removeoutflows


   !!=============================================================================
   !
   SUBROUTINE addexternalinflows(Currentdate)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   currentDate = current date/time
      !  Output:  none
      !  Purpose: adds direct external inflows to nodes at current date.
      !
      USE headers
      USE modinflow
      USE modmassbal
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Currentdate
      !
      ! Local variable declarations
      !
      TYPE(textinflow), POINTER :: inflow
      INTEGER :: j, p
      REAL(KIND=REAL64) :: q, w
      !
      ! End of declarations
      !

      ! --- for each node with a defined external inflow
      DO j = 1, NObjects(E_NODE)
         inflow => NOde(j)%extinflow
         IF (.NOT.associated(inflow)) CYCLE
         ! !inflow

         ! --- get flow inflow
         q = 0.0
         Loop_2_1: DO WHILE (associated(inflow))
            IF (inflow%datatype == FLOW_INFLOW) THEN
               q = inflow_getextinflow(inflow, Currentdate)
               EXIT Loop_2_1
            ELSE IF (associated(inflow%next)) THEN
               inflow => inflow%next
            ELSE
               NULLIFY(inflow)
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
         IF (abs(q) < FLOW_TOL) q = 0.0

         ! --- add flow inflow to node's lateral inflow
         NOde(j)%newlatflow = NOde(j)%newlatflow + q
         CALL massbal_addinflowflow(EXTERNAL_INFLOW, q)

         ! --- add on any inflow (i.e., reverse flow) through an outfall       !(5.0.014 - LR)
         !(5.0.014 - LR)
         !(5.0.014 - LR)
         IF (NOde(j)%datatype == E_OUTFALL .AND. NOde(j)%oldnetinflow < 0.0) q = q - NOde(j) &
               & %oldnetinflow
         !(5.0.014 - LR)

         ! --- get pollutant mass inflows
         inflow => NOde(j)%extinflow
         Loop_2_2: DO WHILE (associated(inflow))
            IF (inflow%datatype/=FLOW_INFLOW) THEN
               p = inflow%param
               w = inflow_getextinflow(inflow, Currentdate)
               IF (inflow%datatype == CONCEN_INFLOW) w = w * q
               NOde(j)%newqual(p) = NOde(j)%newqual(p) + w
               CALL massbal_addinflowqual(EXTERNAL_INFLOW, p, w)
            END IF
            IF (associated(inflow%next)) THEN
               inflow => inflow%next
            ELSE
               NULLIFY(inflow)
               EXIT Loop_2_2
            END IF
         END DO Loop_2_2
      END DO
   END SUBROUTINE addexternalinflows


   !=============================================================================

   FUNCTION routing_getroutingstep(Routingmodel, Fixedstep)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   routingModel = routing method code
      !           fixedStep = user-supplied time step (sec)
      !  Output:  returns a routing time step (sec)
      !  Purpose: determines time step used for flow routing at current time period.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: routing_getroutingstep
      INTEGER, INTENT(IN) :: Routingmodel
      REAL(KIND=REAL64), INTENT(IN) :: Fixedstep
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64), EXTERNAL :: flowrout_getroutingstep
      !
      ! End of declarations
      !

      IF (NObjects(LINK) == 0) THEN
         routing_getroutingstep = REAL(Fixedstep, KIND=KIND(routing_getroutingstep))
      ELSE
         routing_getroutingstep = REAL(flowrout_getroutingstep(Routingmodel, Fixedstep), KIND=KIND(&
               routing_getroutingstep))
      END IF
   END FUNCTION routing_getroutingstep


   !=============================================================================

   FUNCTION routing_open(Routingmodel)
      !
      !  Input:   routingModel = routing method code
      !  Output:  returns an error code
      !  Purpose: initializes the routing analyzer.
      !
      USE consts
      USE enums
      USE headers
      USE modtoposort
      USE report
      USE treatmnt
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: routing_open
      INTEGER, INTENT(IN) :: Routingmodel
      !
      ! Local variable declarations
      !
      INTEGER :: mstat
      EXTERNAL flowrout_init
      !
      ! End of declarations
      !
      !  --- initialize steady state indicator
      INsteadystate = .FALSE.
      !write(24,*) ' in routing_open'

      ! --- open treatment system !NOTE: not doing this for this project
      !    if ( .not. treatmnt_open() ) then
      !        routing_open = ErrorCode
      !        return
      !    end if

      !write(24,*) ' in routing_open 2'
      ! --- topologically sort the links
      IF (allocated(SOrtedlinks)) DEALLOCATE(SOrtedlinks)
      IF (NObjects(LINK) > 0) THEN
         ALLOCATE(SOrtedlinks(NObjects(LINK)), stat=mstat)
         IF (mstat/=0) THEN
            CALL report_writeerrormsg(ERR_MEMORY, "")
            routing_open = ERrorcode
            RETURN
         END IF
         CALL toposort_sortlinks(SOrtedlinks)
         IF (ERrorcode/=0) THEN
            routing_open = ERrorcode
            RETURN
         END IF
      END IF
      !write(24,*) ' in routing_open 3'

      ! --- open any routing interface files
      !call iface_openRoutingFiles() !TODO: later
      IF (ERrorcode/=0) THEN
         routing_open = ERrorcode
         RETURN
      END IF

      ! --- open hot start files
      !    if ( .not. openHotstartFile1() ) then
      !       routing_open = ErrorCode
      !       return
      !    end if
      !    if ( .not.openHotstartFile2() ) then
      !        routing_open = ErrorCode
      !        return
      !    end if

      ! --- initialize the flow routing model
      CALL flowrout_init(Routingmodel)
      !write(24,*) ' in routing_open 4'
      routing_open = ERrorcode
   END FUNCTION routing_open


   SUBROUTINE routing_execute(Routingmodel, Routingstep, Outfl, Sdatim)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   routingModel = routing method code
      !           routingStep = routing time step (sec)
      !           outfl = hspf output file unit number
      !           sdatim = starting date/time of hspf step
      !  Output:  none
      !  Purpose: executes the routing process at the current time period.
      !
      USE consts
      USE enums
      USE headers
      USE moddatetime
      USE modmassbal
      USE modlink
      USE modstats
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: Routingmodel
      REAL(KIND=REAL64), INTENT(IN) :: Routingstep
      INTEGER, INTENT(IN) :: Outfl
      INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
      !
      ! Local variable declarations
      !
      INTEGER :: actioncount, j, lastwrite, mstepcount, nseci, toutfl
      REAL(KIND=REAL64) :: currentdate, nsec, stepflowerror
      INTEGER, EXTERNAL :: flowrout_execute
      INTEGER, DIMENSION(6) :: newdat, sdat
      CHARACTER(30) :: t30
      EXTERNAL node_initinflow, node_setoldhydstate, node_setoldqualstate, qualrout_execute, &
            & timadd
      !
      ! End of declarations
      !

      !(5.0.012 - LR)
      mstepcount = 1 !TODO: this is for .NET compile
      actioncount = 0

      ! --- update continuity with current state
      !     applied over 1/2 of time step
      IF (ERrorcode/=0) RETURN !has error
      CALL massbal_updateroutingtotals(Routingstep / 2.0)

      ! --- evaluate control rules at current date and elapsed time
      currentdate = getdatetime(STartdatetime, NEwroutingtime)
      DO j = 1, NObjects(LINK)
         CALL link_settargetsetting(j) !(5.0.010 - LR)
      END DO

      !    call controls_evaluate(currentDate, currentDate - StartDateTime, &        !(5.0.010 - LR)
      !                     &routingStep/SECperDAY)                                  !(5.0.010 - LR)

      DO j = 1, NObjects(LINK)
         IF (ARrlink(j)%targetsetting/=ARrlink(j)%setting) THEN !(5.0.010 - LR)
            CALL link_setsetting(j, Routingstep) !(5.0.010 - LR)
            actioncount = actioncount + 1 !(5.0.010 - LR)
         END IF !(5.0.010 - LR)
      END DO !(5.0.010 - LR)

      ! --- update value of elapsed routing time (in milliseconds)
      OLdroutingtime = NEwroutingtime
      NEwroutingtime = NEwroutingtime + 1000.0 * Routingstep
      currentdate = getdatetime(STartdatetime, NEwroutingtime)

      ! --- initialize mass balance totals for time step
      stepflowerror = massbal_getstepflowerror() !(5.0.012 - LR)
      CALL massbal_inittimesteptotals()

      ! --- replace old water quality state with new state
      IF (NObjects(E_POLLUT) > 0) THEN
         DO j = 1, NObjects(E_NODE)
            CALL node_setoldqualstate(j)
         END DO
         DO j = 1, NObjects(LINK)
            CALL link_setoldqualstate(j)
         END DO
      END IF

      ! --- add lateral inflows to nodes
      DO j = 1, NObjects(E_NODE)
         NOde(j)%oldlatflow = NOde(j)%newlatflow
         NOde(j)%newlatflow = 0.0
      END DO
      CALL addexternalinflows(currentdate)
      !    call addDryWeatherInflows(currentDate)
      !    call addWetWeatherInflows(NewRoutingTime)
      !    call addGroundwaterInflows(NewRoutingTime)
      !    call addRdiiInflows(currentDate)
      !    call addIfaceInflows(currentDate)

      ! --- check if can skip steady state periods
      IF (SKipsteadystate) THEN
         IF (abs(OLdroutingtime - 0.0) < tiny(1.0) .OR. actioncount > 0 .OR. abs(stepflowerror) &
               & > FLOW_ERR_TOL .OR. systemhaschanged(Routingmodel)) THEN
            ! !(5.0.012 - LR)
            INsteadystate = .FALSE.
         ELSE
            INsteadystate = .TRUE.
         END IF
      END IF

      ! --- find new hydraulic state if system has changed
      IF (.NOT.INsteadystate) THEN
         ! --- replace old hydraulic state values with current ones
         DO j = 1, NObjects(LINK)
            CALL link_setoldhydstate(j)
         END DO

         DO j = 1, NObjects(E_NODE)
            CALL node_setoldhydstate(j)
            CALL node_initinflow(j, Routingstep)
         END DO

         ! --- route flow through the drainage network
         IF (NObjects(LINK) > 0) mstepcount = flowrout_execute(NObjects(LINK), SOrtedlinks, &
               & Routingmodel, Routingstep)
      END IF

      ! --- route quality through the drainage network
      IF (NObjects(E_POLLUT) > 0 .AND. .NOT.IGnorequality) CALL qualrout_execute(Routingstep)
      !(5.0.014 - LR)

      nsec = (currentdate - 2.0) * 86400.0
      nseci = nint(nsec)
      sdat(1) = Sdatim(1)
      sdat(2) = Sdatim(2)
      sdat(3) = Sdatim(3)
      sdat(4) = Sdatim(4)
      sdat(5) = Sdatim(5)
      sdat(6) = 0
      CALL timadd(sdat, 1, 1, nseci, newdat)

      IF (NObjects(E_POLLUT) > 0) THEN
         IF (Outfl < 0) THEN
            IF (nsec <= REportstep) THEN
               toutfl = -1 * Outfl
               WRITE(t30, "(6I5)") newdat(1), newdat(2), newdat(3), newdat(4), newdat(5), &
                     & newdat(6)
               WRITE(toutfl, "(A30,400(F10.3))") t30, (NOde(j)%inflow, j = 1, NObjects(E_NODE)), &
                     & (NOde(j)%newdepth, j = 1, NObjects(E_NODE)), &
                     & (NOde(j)%newvolume, j = 1, NObjects(E_NODE)), &
                     & (NOde(j)%newqual(1), j = 1, NObjects(E_NODE))
            END IF
         ELSE IF (Outfl > 0) THEN
            lastwrite = (REportstep * 2) + 1
            IF (nsec > REportstep .AND. nsec <= lastwrite) THEN
               WRITE(t30, "(6I5)") newdat(1), newdat(2), newdat(3), newdat(4), newdat(5), &
                     & newdat(6)
               WRITE(Outfl, "(A30,400(F10.3))") t30, (NOde(j)%inflow, j = 1, NObjects(E_NODE)), &
                     & (NOde(j)%newdepth, j = 1, NObjects(E_NODE)), &
                     & (NOde(j)%newvolume, j = 1, NObjects(E_NODE)), &
                     & (NOde(j)%newqual(1), j = 1, NObjects(E_NODE))
            END IF
         END IF
      ELSE IF (Outfl < 0) THEN
         IF (nsec <= REportstep) THEN
            toutfl = -1 * Outfl
            WRITE(t30, "(6I5)") newdat(1), newdat(2), newdat(3), newdat(4), newdat(5), newdat(6)
            WRITE(toutfl, "(A30,300(F10.3))") t30, (NOde(j)%inflow, j = 1, NObjects(E_NODE)), &
                  & (NOde(j)%newdepth, j = 1, NObjects(E_NODE)), &
                  & (NOde(j)%newvolume, j = 1, NObjects(E_NODE))
         END IF
      ELSE IF (Outfl > 0) THEN
         lastwrite = (REportstep * 2) + 1
         IF (nsec > REportstep .AND. nsec <= lastwrite) THEN
            WRITE(t30, "(6I5)") newdat(1), newdat(2), newdat(3), newdat(4), newdat(5), newdat(6)
            WRITE(Outfl, "(A30,300(F10.3))") t30, (NOde(j)%inflow, j = 1, NObjects(E_NODE)), &
                  & (NOde(j)%newdepth, j = 1, NObjects(E_NODE)), &
                  & (NOde(j)%newvolume, j = 1, NObjects(E_NODE))
         END IF
      END IF

      ! --- remove evaporation, infiltration & system outflows from nodes       !(5.0.015 - LR)
      !    call removeStorageLosses()                                                     !(5.0.019
      ! - LR)
      CALL removeoutflows()

      ! --- update continuity with new totals
      !     applied over 1/2 of routing step
      CALL massbal_updateroutingtotals(Routingstep / 2.0)

      ! --- update summary statistics
      IF (RPtflags%flowstats .AND. NObjects(LINK) > 0) CALL stats_updateflowstats(Routingstep, &
            & currentdate, mstepcount, INsteadystate)
   END SUBROUTINE routing_execute


   !=============================================================================

   FUNCTION systemhaschanged(Routingmodel)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   none
      !  Output:  returns TRUE if external inflows or hydraulics have changed
      !           from the previous time step
      !  Purpose: checks if the hydraulic state of the system has changed from
      !           the previous time step.
      !
      USE consts
      USE enums
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      LOGICAL :: systemhaschanged
      INTEGER, INTENT(IN) :: Routingmodel
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: diff
      INTEGER :: j
      !
      ! End of declarations
      !

      ! --- check if external inflows or outflows have changed           !(5.0.012 - LR)
      DO j = 1, NObjects(E_NODE)
         !(5.0.012 - LR)
         diff = NOde(j)%oldlatflow - NOde(j)%newlatflow
         IF (abs(diff) > LATERAL_FLOW_TOL) THEN
            systemhaschanged = .TRUE. !(5.0.012 - LR)
            RETURN
         END IF
         IF (NOde(j)%datatype == E_OUTFALL .OR. NOde(j)%degree == 0) THEN !(5.0.012 - LR)
            diff = NOde(j)%oldflowinflow - NOde(j)%inflow !(5.0.012 - LR)
            IF (abs(diff) > LATERAL_FLOW_TOL) THEN
               systemhaschanged = .TRUE. !(5.0.012 - LR)
               RETURN
            END IF
         END IF !(5.0.012 - LR)
      END DO
      systemhaschanged = .FALSE.
   END FUNCTION systemhaschanged
END MODULE modrouting
