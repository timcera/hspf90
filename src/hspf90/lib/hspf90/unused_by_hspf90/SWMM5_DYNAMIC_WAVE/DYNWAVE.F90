!include 'headers.f95'
!include 'xsect.f95'
!include 'link.f95'
MODULE dynwave
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   REAL(KIND=REAL64), PARAMETER :: PMINSURFAREA = 12.566, MAXVELOCITY = 50.0, MINTIMESTEP = 0.5, &
         & OMEGA_DW = 0.5, STOP_TOL = 0.005
   INTEGER, PARAMETER :: MAXSTEPS = 8
   !
   ! Derived Type definitions
   !
   TYPE txnode
      LOGICAL :: converged
      REAL(KIND=REAL64) :: newsurfarea
      REAL(KIND=REAL64) :: oldsurfarea
      REAL(KIND=REAL64) :: sumdqdh
      REAL(KIND=REAL64) :: dydt
   END TYPE txnode
   TYPE txlink
      LOGICAL :: bypassed
      REAL(KIND=REAL64) :: surfarea1
      REAL(KIND=REAL64) :: surfarea2
   END TYPE txlink
   !
   ! Local variable declarations
   !
   LOGICAL :: converged
   REAL(KIND=REAL64) :: criticaldepth, fasnh, minsurfareaft2, normaldepth, omega, variablestep
   INTEGER :: steps
   TYPE(txlink), ALLOCATABLE, DIMENSION(:) :: xlink
   TYPE(txnode), ALLOCATABLE, DIMENSION(:) :: xnode
   !
   ! End of declarations
   !
   ! -----------------------------------------------------------------------------
   !    dynwave.c
   !
   !    Project:  EPA SWMM5
   !    Version:  5.0
   !    Date:     3/11/08  (5.0.013)
   !              1/21/09  (5.0.014)
   !              4/10/09  (5.0.015)
   !              6/22/09  (5.0.016)
   !              10/7/09  (5.0.017)
   !              11/18/09 (5.0.018)
   !              07/30/10 (5.0.019)
   !              04/20/11 (5.0.022)
   !    Author:   L. Rossman
   !              R. Dickinson
   !
   !    Dynamic wave flow routing functions.
   !
   !    This module solves the dynamic wave flow routing equations using
   !    Picard Iterations (i.e., a method of successive approximations)
   !    to solve the explicit form of the continuity and momentum equations
   !    for conduits.
   !
   !    All previous change comments prior to release 5.0.013 were removed
   !    to improve readability.
   !
   ! -----------------------------------------------------------------------------

   ! -----------------------------------------------------------------------------
   !      Constants for dynwave
   ! -----------------------------------------------------------------------------
   !  min. nodal surface area (~4 ft diam.)
   !  max. allowable velocity (ft/sec)
   !  min. time step (sec)
   !  under-relaxation parameter
   !  Picard iteration stop criterion

   ! -----------------------------------------------------------------------------
   !   Data Structures
   ! -----------------------------------------------------------------------------
   !  max. number of Picard iterations (5.0.019 - LR)
   !  TRUE if iterations for a node done
   !  current surface area (ft2)
   !  previous surface area (ft2)
   !  sum of dqdh from adjoining links

   !  change in depth w.r.t. time (ft/sec)
   !  TRUE if can bypass calcs. for a link
   !  surf. area at upstrm end of link (ft2)

   ! -----------------------------------------------------------------------------
   !   Shared Variables
   ! -----------------------------------------------------------------------------
   !  surf. area at dnstrm end of link (ft2)
   !  actual min. nodal surface area (ft2)
   !  size of variable time step (sec)
   !  actual under-relaxation parameter
   !  critical flow depth (ft)
   !  normal flow depth (ft)
   !  fraction between norm. & crit. depth
   !  TRUE if Picard iterations converged

   ! -----------------------------------------------------------------------------
   !   External functions (declared in funcs.h)
   ! -----------------------------------------------------------------------------
   !   dynwave_init            (called by flowrout_init)
   !   dynwave_getRoutingStep  (called by flowrout_getRoutingStep)
   !   dynwave_execute         (called by flowrout_execute)

   ! -----------------------------------------------------------------------------
   !   Function declarations
   ! -----------------------------------------------------------------------------
   !static void   execRoutingStep(int links(), double dt)
   !static void   initNodeState(int i)
   !static void   findConduitFlow(int i, double dt)
   !static void   findNonConduitFlow(int i, double dt)
   !static double getModPumpFlow(int i, double q, double dt)
   !static void   updateNodeFlows(int i, double q)
   !
   !static double getConduitFlow(int link, double qin, double dt)
   !static int    getFlowClass(int link, double q, double h1, double h2,
   !              double y1, double y2)
   !static void   findSurfArea(int link, double length, double* h1, double* h2,
   !              double* y1, double* y2)
   !static double findLocalLosses(int link, double a1, double a2, double aMid,
   !              double q)
   !static void   findNonConduitSurfArea(int link)
   !
   !static double getWidth(TXsect* xsect, double y)
   !static double getArea(TXsect* xsect, double y)
   !static double getHydRad(TXsect* xsect, double y)
   !static double checkNormalFlow(int j, double q, double y1, double y2,           ! (5.0.019 - LR)
   !              double a1, double r1)                                           ! (5.0.019 - LR)
   !
   !static void   setNodeDepth(int node, double dt)
   !static double getFloodedDepth(int i, int canPond, double dV, double yNew,      ! (5.0.014 - LR)
   !              double yMax, double dt)                                         ! (5.0.014 - LR)
   !
   !static double getVariableStep(double maxStep)
   !static double getLinkStep(double tMin, int *minLink)
   !static double getNodeStep(double tMin, int *minNode)
   !
   !static void   checkCapacity(int j)

   ! =============================================================================
CONTAINS !  number of Picard iterations
   SUBROUTINE dynwave_init()
      !
      !   Input:   none
      !   Output:  none
      !   Purpose: initializes dynamic wave routing method.
      !
      USE consts
      USE enums
      USE headers
      USE swmm5futil
      !
      ! Local variable declarations
      !
      INTEGER :: i
      !
      ! End of declarations
      !

      !real(kind=dpw) :: UCF

      VAriablestep = 0.0
      IF (abs(MInsurfarea - 0.0) < tiny(1.0)) THEN
         MInsurfareaft2 = PMINSURFAREA
      ELSE
         MInsurfareaft2 = MInsurfarea / ucf(LENGTH) / ucf(LENGTH)
      END IF

      IF (allocated(XNode)) DEALLOCATE(XNode)
      IF (allocated(XLink)) DEALLOCATE(XLink)
      ALLOCATE(XNode(NObjects(E_NODE)))
      ALLOCATE(XLink(NObjects(LINK)))

      !  --- initialize node surface areas
      DO i = 1, NObjects(E_NODE)
         XNode(i)%newsurfarea = 0.0
         XNode(i)%oldsurfarea = 0.0
      END DO
      DO i = 1, NObjects(LINK)
         ARrlink(i)%flowclass = DRY
         ARrlink(i)%dqdh = 0.0
      END DO
   END SUBROUTINE dynwave_init


   ! =============================================================================

   SUBROUTINE dynwave_close()
      !
      !   Input:   none
      !   Output:  none
      !   Purpose: frees memory allocated for dynamic wave routing method.
      !
      DEALLOCATE(XNode)
      DEALLOCATE(XLink)
   END SUBROUTINE dynwave_close


   ! =============================================================================

   FUNCTION dynwave_getroutingstep(Fixedstep)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   fixedStep = user-supplied fixed time step (sec)
      !   Output:  returns routing time step (sec)
      !   Purpose: computes variable routing time step if applicable.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: dynwave_getroutingstep
      REAL(KIND=REAL64), INTENT(IN) :: Fixedstep
      !
      ! End of declarations
      !
      !  --- use user-supplied fixed step if variable step option turned off
      !      or if its smaller than the min. allowable variable time step
      IF (abs(COurantfactor - 0.0) < tiny(1.0)) THEN
         dynwave_getroutingstep = REAL(Fixedstep, KIND=KIND(dynwave_getroutingstep))
         RETURN
      END IF
      IF (Fixedstep < MINTIMESTEP) THEN
         dynwave_getroutingstep = REAL(Fixedstep, KIND=KIND(dynwave_getroutingstep))
         RETURN
      END IF

      !  --- at start of simulation (when current variable step is zero)
      !      use the minimum allowable time step
      IF (abs(VAriablestep - 0.0) < tiny(1.0)) THEN
         VAriablestep = MINTIMESTEP
         !  --- otherwise compute variable step based on current flow solution
      ELSE
         VAriablestep = getvariablestep(Fixedstep)
      END IF

      !  --- adjust step to be a multiple of a millisecond
      VAriablestep = floor(1000.0 * VAriablestep) / 1000.0

      dynwave_getroutingstep = REAL(VAriablestep, KIND=KIND(dynwave_getroutingstep))
   END FUNCTION dynwave_getroutingstep


   ! =============================================================================

   FUNCTION dynwave_execute(Links, Tstep)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   links = array of topo sorted links indexes
      !            tStep = time step (sec)
      !   Output:  returns number of iterations used
      !   Purpose: routes flows through drainage network over current time step.
      !

      USE consts
      USE enums
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: dynwave_execute
      INTEGER, INTENT(IN), DIMENSION(:) :: Links
      REAL(KIND=REAL64), INTENT(IN) :: Tstep
      !
      ! Local variable declarations
      !
      INTEGER :: i
      !
      ! End of declarations
      !

      !  --- initialize
      IF (ERrorcode/=0) THEN
         dynwave_execute = 0
         RETURN
      END IF

      STeps = 0
      COnverged = .FALSE.
      OMega = OMEGA_DW
      DO i = 1, NObjects(E_NODE)
         XNode(i)%COnverged = .FALSE.
         XNode(i)%dydt = 0.0
      END DO
      DO i = 1, NObjects(LINK)
         XLink(i)%bypassed = .FALSE.
         XLink(i)%surfarea1 = 0.0
         XLink(i)%surfarea2 = 0.0
      END DO

      !  --- a2 preserves conduit area from solution at last time step
      DO i = 1, NLinks(E_CONDUIT)
         COnduit(i)%a2 = COnduit(i)%a1
      END DO
      !  --- keep iterating until convergence
      Loop_1_1: DO WHILE (STeps < MAXSTEPS)
         !  --- execute a routing step & check for nodal convergence
         CALL execroutingstep(Links, Tstep)
         STeps = STeps + 1
         IF (STeps > 1) THEN
            IF (COnverged) EXIT Loop_1_1
            !break

            !  --- check if link calculations can be skipped in next step
            DO i = 1, NObjects(LINK)
               IF (XNode(ARrlink(i)%node1)%COnverged .AND. XNode(ARrlink(i)%node2)%COnverged) &
                     & THEN
                  XLink(i)%bypassed = .TRUE.
               ELSE
                  XLink(i)%bypassed = .FALSE.
               END IF
            END DO
         END IF
      END DO Loop_1_1

      !   --- identify any capacity-limited conduits
      DO i = 1, NObjects(LINK)
         CALL checkcapacity(i)
      END DO
      dynwave_execute = STeps
   END FUNCTION dynwave_execute


   ! =============================================================================

   SUBROUTINE execroutingstep(Links, Dt)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   links = array of link indexes
      !            dt    = time step (sec)
      !   Output:  none
      !   Purpose: solves momentum eq. in links and continuity eq. at nodes
      !            over specified time step.
      !
      USE consts
      USE enums
      USE headers
      USE modlink
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN), DIMENSION(:) :: Links
      REAL(KIND=REAL64), INTENT(IN) :: Dt
      !
      ! Local variable declarations
      !
      INTEGER :: i
      REAL(KIND=REAL64) :: yold
      !
      ! End of declarations
      !
      !  node or link index
      !write(24,*) 'in execRoutingStep'

      !  --- re-initialize state of each node
      DO i = 1, NObjects(E_NODE)
         !  old node depth (ft)
         CALL initnodestate(i)
      END DO
      COnverged = .TRUE.

      !  --- find new flows in conduit links and non-conduit links
      DO i = 1, NObjects(LINK)
         CALL findconduitflow(Links(i), Dt)
      END DO
      DO i = 1, NObjects(LINK)
         CALL findnonconduitflow(Links(i), Dt)
      END DO

      !  --- compute outfall depths based on flow in connecting link
      DO i = 1, NObjects(LINK)
         CALL link_setoutfalldepth(i)
      END DO

      !  --- compute new depth for all non-outfall nodes and determine if
      !      depth change from previous iteration is below tolerance
      DO i = 1, NObjects(E_NODE)
         IF (NOde(i)%datatype == E_OUTFALL) CYCLE !continue
         yold = NOde(i)%newdepth
         CALL setnodedepth(i, Dt)
         XNode(i)%COnverged = .TRUE.
         IF (abs(yold - NOde(i)%newdepth) > STOP_TOL) THEN
            COnverged = .FALSE.
            XNode(i)%COnverged = .FALSE.
         END IF
      END DO
   END SUBROUTINE execroutingstep


   ! =============================================================================

   SUBROUTINE initnodestate(I)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   i = node index
      !   Output:  none
      !   Purpose: initializes node's surface area, inflow & outflow
      !
      USE consts
      USE enums
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: I
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64), EXTERNAL :: node_getpondedarea, node_getsurfarea
      !
      ! End of declarations
      !

      !  --- initialize nodal surface area
      IF (ALlowponding) THEN
         XNode(I)%newsurfarea = node_getpondedarea(I, NOde(I)%newdepth)
      ELSE
         XNode(I)%newsurfarea = node_getsurfarea(I, NOde(I)%newdepth)
      END IF
      IF (XNode(I)%newsurfarea < MInsurfareaft2) XNode(I)%newsurfarea = MInsurfareaft2

      !  --- initialize nodal inflow & outflow
      !write(24,*) 'dynwave NODE INFLOW ',i,Node(i)%newLatFlow
      NOde(I)%inflow = NOde(I)%newlatflow
      NOde(I)%outflow = 0.0
      XNode(I)%sumdqdh = 0.0
   END SUBROUTINE initnodestate


   ! =============================================================================

   SUBROUTINE findconduitflow(I, Dt)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   i = link index
      !            dt = time step (sec)
      !   Output:  none
      !   Purpose: finds new flow in a conduit-type link
      !
      USE consts
      USE enums
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: I
      REAL(KIND=REAL64), INTENT(IN) :: Dt
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: barrels, qold
      !
      ! End of declarations
      !

      !  old link flow (cfs)

      !  --- do nothing if link not a conduit
      IF (ARrlink(I)%datatype/=E_CONDUIT .OR. ARrlink(I)%xsect%datatype == DUMMY) RETURN
      !  number of barrels in conduit

      !  --- get link flow from last "full" time step
      qold = ARrlink(I)%oldflow

      !  --- solve momentum eqn. to update conduit flow
      IF (.NOT.XLink(I)%bypassed) THEN
         ARrlink(I)%dqdh = 0.0
         ARrlink(I)%newflow = getconduitflow(I, qold, Dt)
      END IF
      !  NOTE: if link was bypassed, then its flow and surface area values
      !        from the previous iteration will still be valid.

      !  --- add surf. area contributions to upstream/downstream nodes
      barrels = COnduit(ARrlink(I)%subindex)%barrels
      XNode(ARrlink(I)%node1)%newsurfarea = XNode(ARrlink(I)%node1)%newsurfarea + XLink(I) &
            & %surfarea1 * barrels
      XNode(ARrlink(I)%node2)%newsurfarea = XNode(ARrlink(I)%node2)%newsurfarea + XLink(I) &
            & %surfarea2 * barrels

      !  --- update summed value of dqdh at each end node
      XNode(ARrlink(I)%node1)%sumdqdh = XNode(ARrlink(I)%node1)%sumdqdh + ARrlink(I)%dqdh
      XNode(ARrlink(I)%node2)%sumdqdh = XNode(ARrlink(I)%node2)%sumdqdh + ARrlink(I)%dqdh

      !  --- update outflow/inflow at upstream/downstream nodes
      CALL updatenodeflows(I, ARrlink(I)%newflow)
   END SUBROUTINE findconduitflow


   ! =============================================================================

   SUBROUTINE findnonconduitflow(I, Dt)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   i = link index
      !            dt = time step (sec)
      !   Output:  none
      !   Purpose: finds new flow in a non-conduit-type link
      !
      USE consts
      USE enums
      USE headers
      USE modlink
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: I
      REAL(KIND=REAL64), INTENT(IN) :: Dt
      !
      ! Local variable declarations
      !
      INTEGER :: k, m
      REAL(KIND=REAL64) :: qlast, qnew
      !
      ! End of declarations
      !

      !  previous link flow (cfs)

      !  --- ignore non-dummy conduit links
      IF (ARrlink(I)%datatype == E_CONDUIT .AND. ARrlink(I)%xsect%datatype/=DUMMY) RETURN
      !  new link flow (cfs)

      !  --- update flow in link if not bypassed
      IF (.NOT.XLink(I)%bypassed) THEN
         !  --- get link flow from last iteration
         qlast = ARrlink(I)%newflow
         ARrlink(I)%dqdh = 0.0

         !  --- get new inflow to link from its upstream node
         !      (link_getInflow returns 0 if flap gate closed or pump is offline)
         qnew = link_getinflow(I)
         IF (ARrlink(I)%datatype == E_PUMP) qnew = getmodpumpflow(I, qnew, Dt)

         !  --- find surface area at each end of link
         CALL findnonconduitsurfarea(I)

         !  --- apply under-relaxation with flow from previous iteration
         !  --- do not allow flow to change direction without first being 0
         IF (STeps > 0 .AND. ARrlink(I)%datatype/=E_PUMP) THEN ! (5.0.014 - LR)
            qnew = (1.0 - OMega) * qlast + OMega * qnew
            IF (qnew * qlast < 0.0) qnew = 0.001 * sgn(qnew)
         END IF
         ARrlink(I)%newflow = qnew
      END IF

      !  --- add surf. area contributions to upstream/downstream nodes
      XNode(ARrlink(I)%node1)%newsurfarea = XNode(ARrlink(I)%node1)%newsurfarea + XLink(I) &
            & %surfarea1
      XNode(ARrlink(I)%node2)%newsurfarea = XNode(ARrlink(I)%node2)%newsurfarea + XLink(I) &
            & %surfarea2

      !  --- update summed value of dqdh at each end node
      !      (but not for discharge node of Type 4 pumps)
      XNode(ARrlink(I)%node1)%sumdqdh = XNode(ARrlink(I)%node1)%sumdqdh + ARrlink(I)%dqdh
      IF (ARrlink(I)%datatype == E_PUMP) THEN
         k = ARrlink(I)%subindex
         m = PUmp(k)%pumpcurve
         IF (CUrve(m)%curvetype/=PUMP4_CURVE) XNode(ARrlink(I)%node2) &
               & %sumdqdh = XNode(ARrlink(I)%node2)%sumdqdh + ARrlink(I)%dqdh
      ELSE
         XNode(ARrlink(I)%node2)%sumdqdh = XNode(ARrlink(I)%node2)%sumdqdh + ARrlink(I)%dqdh
      END IF

      !  --- update outflow/inflow at upstream/downstream nodes
      CALL updatenodeflows(I, ARrlink(I)%newflow)
   END SUBROUTINE findnonconduitflow


   ! =============================================================================

   FUNCTION getmodpumpflow(I, Q, Dt)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   i = link index
      !            q = pump flow from pump curve (cfs)
      !            dt = time step (sec)
      !   Output:  returns modified pump flow rate (cfs)
      !   Purpose: modifies pump curve pumping rate depending on amount of water
      !            available at pump's inlet node.
      !
      USE consts
      USE enums
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getmodpumpflow
      INTEGER, INTENT(IN) :: I
      REAL(KIND=REAL64), INTENT(INOUT) :: Q
      REAL(KIND=REAL64), INTENT(IN) :: Dt
      !
      ! Local variable declarations
      !
      INTEGER :: j, k
      REAL(KIND=REAL64) :: netflowvolume, newnetinflow, y
      REAL(KIND=REAL64), EXTERNAL :: node_getmaxoutflow
      !
      ! End of declarations
      !

      !  pump's inlet node index

      !  pump's index
      !  inflow - outflow rate (cfs)
      !  inflow - outflow volume (ft3)

      j = ARrlink(I)%node1
      !  node depth (ft)
      k = ARrlink(I)%subindex

      IF (abs(Q - 0.0) < tiny(1.0)) THEN
         getmodpumpflow = REAL(Q, KIND=KIND(getmodpumpflow))
         RETURN
      END IF

      !  --- case where inlet node is a storage node:
      !      prevent node volume from going negative
      IF (NOde(j)%datatype == E_STORAGE) THEN
         getmodpumpflow = REAL(node_getmaxoutflow(j, Q, Dt), KIND=KIND(getmodpumpflow))
         RETURN
      END IF

      !  --- case where inlet is a non-storage node
      SELECT CASE (PUmp(k)%datatype)
         !  --- for Type1 pump, a volume is computed for inlet node,
         !      so make sure it doesn't go negative
      CASE (TYPE1_PUMP)
         getmodpumpflow = REAL(node_getmaxoutflow(j, Q, Dt), KIND=KIND(getmodpumpflow))
         RETURN

         !  --- for other types of pumps, if pumping rate would make depth
         !      at upstream node negative, then set pumping rate = inflow
      CASE (TYPE2_PUMP)
      CASE (TYPE4_PUMP)
      CASE (TYPE3_PUMP)
         newnetinflow = NOde(j)%inflow - NOde(j)%outflow - Q
         netflowvolume = 0.5 * (NOde(j)%oldnetinflow + newnetinflow) * Dt
         y = NOde(j)%olddepth + netflowvolume / XNode(j)%newsurfarea
         IF (y <= 0.0) THEN
            getmodpumpflow = REAL(NOde(j)%inflow, KIND=KIND(getmodpumpflow))
            RETURN
         END IF
      END SELECT

      getmodpumpflow = REAL(Q, KIND=KIND(getmodpumpflow))
   END FUNCTION getmodpumpflow


   ! =============================================================================

   SUBROUTINE findnonconduitsurfarea(I)
      !
      !   Input:   i = link index
      !   Output:  none
      !   Purpose: finds the surface area contributed by a non-conduit
      !            link to its upstream and downstream nodes.
      !
      USE consts
      USE enums
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: I
      !
      ! End of declarations
      !
      IF (ARrlink(I)%datatype == E_ORIFICE) THEN
         XLink(I)%surfarea1 = ORifice(ARrlink(I)%subindex)%surfarea / 2.0
         !  --- no surface area for weirs to maintain SWMM 4 compatibility
         !    else if ( arrLink(i)%datatype == E_WEIR )
         !    {
         !        Xlink(i)%surfArea1 = Weir(arrLink(i)%subIndex)%surfArea / 2.
         !    }
      ELSE
         XLink(I)%surfarea1 = 0.0
      END IF

      ! !   Following segment modified for release 5.0.019.  ! !                     ! (5.0.019 -
      ! LR)
      XLink(I)%surfarea2 = XLink(I)%surfarea1
      IF (ARrlink(I)%flowclass == UP_CRITICAL .OR. NOde(ARrlink(I)%node1)%datatype == E_STORAGE) &
            THEN
         XLink(I)%surfarea1 = 0.0
      END IF
      IF (ARrlink(I)%flowclass == DN_CRITICAL .OR. NOde(ARrlink(I)%node2)%datatype == E_STORAGE) &
            THEN
         XLink(I)%surfarea2 = 0.0
      END IF
   END SUBROUTINE findnonconduitsurfarea


   ! =============================================================================

   SUBROUTINE updatenodeflows(I, Q)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   i = link index
      !            q = link flow rate (cfs)
      !   Output:  none
      !   Purpose: updates cumulative inflow & outflow at link's end nodes.
      !
      USE consts
      USE enums
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: I
      REAL(KIND=REAL64), INTENT(IN) :: Q
      !
      ! End of declarations
      !
      !write(24,*) 'dynwave update node flows ',i,q
      IF (Q >= 0.0) THEN
         NOde(ARrlink(I)%node1)%outflow = NOde(ARrlink(I)%node1)%outflow + Q
         NOde(ARrlink(I)%node2)%inflow = NOde(ARrlink(I)%node2)%inflow + Q
      ELSE
         NOde(ARrlink(I)%node1)%inflow = NOde(ARrlink(I)%node1)%inflow - Q
         NOde(ARrlink(I)%node2)%outflow = NOde(ARrlink(I)%node2)%outflow - Q
      END IF
   END SUBROUTINE updatenodeflows


   ! =============================================================================

   FUNCTION getconduitflow(J, Qold, Dt)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   j        = link index
      !            qOld     = flow from previous iteration (cfs)
      !            dt       = time step (sec)
      !   Output:  returns new flow value (cfs)
      !   Purpose: updates flow in conduit link by solving finite difference
      !            form of continuity and momentum equations.
      !
      USE consts
      USE enums
      USE headers
      USE modlink
      USE modxsect
      USE forcemain
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getconduitflow
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Qold
      REAL(KIND=REAL64), INTENT(IN) :: Dt
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: a1, a2, amid, aold, awtd, barrels, denom, dq1, dq2, dq3, dq4, dq5, h1, &
            h2, &
            & mlength, q, qlast, qoldb, r1, rho, rmid, rwtd, sigma, v, y1, y2, ymid, z1, z2
      LOGICAL :: isfull, tf
      INTEGER :: k, n1, n2
      TYPE(txsect) :: xsect
      !
      ! End of declarations
      !

      !  index of conduit
      !  indexes of end nodes
      !  upstream/downstream invert elev. (ft)
      !  upstream/dounstream flow heads (ft)
      !  upstream/downstream flow depths (ft)
      !  upstream/downstream flow areas (ft2)
      !  upstream hyd. radius (ft)
      !  mid-stream or avg. values of y, r, & a
      !  upstream weighted area & hyd. radius
      !  flow from previous iteration (cfs)
      !  area from previous time step (ft2)
      !  velocity (ft/sec)
      !  upstream weighting factor
      !  inertial damping factor
      !  effective conduit mlength (ft)
      !  terms in momentum eqn.
      !  denominator of flow update formula
      !  new flow value (cfs)

      !TXsect* xsect = &arrLink(j).xsect    !  ptr. to conduit's cross section data
      !type(TXsect), pointer :: xsect !use pointer as to not recreate a local copy
      !xsect => arrLink(j)%xsect !  ptr. to conduit's cross section data
      xsect = ARrlink(J)%xsect !  number of barrels in conduit
      isfull = .FALSE. !  TRUE if conduit flowing full

      !  --- get most current heads at upstream and downstream ends of conduit
      k = ARrlink(J)%subindex
      n1 = ARrlink(J)%node1
      n2 = ARrlink(J)%node2
      !write(24,*) 'dynwave invert elev ',Node(n1)%invertElev,arrLink(j)%offset1
      !write(24,*) 'dynwave invert elev ',Node(n1)%newDepth,Node(n1)%invertElev
      z1 = NOde(n1)%invertelev + ARrlink(J)%offset1
      z2 = NOde(n2)%invertelev + ARrlink(J)%offset2
      h1 = NOde(n1)%newdepth + NOde(n1)%invertelev
      h2 = NOde(n2)%newdepth + NOde(n2)%invertelev
      !write(24,*) 'dynwave h1 h2 ',z1,z2,h1,h2
      h1 = max(h1, z1)
      h2 = max(h2, z2)

      !  --- get unadjusted upstream and downstream flow depths in conduit
      !     (flow depth = head in conduit - elev. of conduit invert)
      y1 = h1 - z1
      y2 = h2 - z2
      y1 = max(y1, FUDGE)
      y2 = max(y2, FUDGE)

      !  --- flow depths can't exceed full depth of conduit
      y1 = min(y1, xsect%yfull)
      y2 = min(y2, xsect%yfull)

      !  --- get flow from last time step & previous iteration
      barrels = COnduit(k)%barrels
      qoldb = Qold / barrels
      qlast = COnduit(k)%q1

      !  -- get area from solution at previous time step
      aold = COnduit(k)%a2
      aold = max(aold, FUDGE)

      !  --- use Courant-modified mlength instead of conduit's actual mlength
      mlength = COnduit(k)%modlength

      !  --- find flow classification & corresponding surface area
      !      contributions to upstream and downstream nodes
      ARrlink(J)%flowclass = INT(getflowclass(J, qlast, h1, h2, y1, y2), KIND=KIND(ARrlink(J)%&
            flowclass))
      !call findSurfArea(j, mlength, &h1, &h2, &y1, &y2)
      CALL findsurfarea(J, mlength, h1, h2, y1, y2)

      !  --- compute area at each end of conduit & hyd. radius at upstream end
      a1 = getarea(xsect, y1)
      a2 = getarea(xsect, y2)
      r1 = gethydrad(xsect, y1)

      !  --- compute area & hyd. radius at midpoint
      ymid = 0.5 * (y1 + y2)
      amid = getarea(xsect, ymid)
      rmid = gethydrad(xsect, ymid)

      !  --- alternate approach not currently used, but might produce better
      !      Bernoulli energy balance for steady flows
      ! aMid = (a1+a2)/2.0
      ! rMid = (r1+getHydRad(xsect,y2))/2.0

      !  --- check if conduit is flowing full
      IF (y1 >= xsect%yfull .AND. y2 >= xsect%yfull) isfull = .TRUE.

      !  --- set new flow to zero if conduit is dry or if flap gate is closed
      IF (ARrlink(J)%flowclass == DRY .OR. ARrlink(J)%flowclass == UP_DRY .OR. ARrlink(J) &
            & %flowclass == DN_DRY .OR. ARrlink(J)%isclosed .OR. amid <= FUDGE) THEN
         COnduit(k)%a1 = 0.5 * (a1 + a2)
         COnduit(k)%q1 = 0.0
         COnduit(k)%q2 = 0.0
         ARrlink(J)%dqdh = GRAVITY * Dt * amid / mlength * barrels
         ARrlink(J)%FROUDE = 0.0
         ARrlink(J)%newdepth = min(ymid, ARrlink(J)%xsect%yfull)
         ARrlink(J)%newvolume = COnduit(k)%a1 * link_getlength(J) * barrels ! (5.0.015 - LR)
         getconduitflow = 0
         RETURN
      END IF

      !  --- compute velocity from last flow estimate
      v = qlast / amid
      IF (abs(v) > MAXVELOCITY) v = MAXVELOCITY * sgn(qlast)

      !  --- compute Froude No.
      ARrlink(J)%FROUDE = link_getfroude(J, v, ymid)
      IF (ARrlink(J)%flowclass == SUBCRITICAL .AND. ARrlink(J)%FROUDE > 1.0) ARrlink(J) &
            & %flowclass = SUPCRITICAL

      !  --- find inertial damping factor (sigma)
      IF (ARrlink(J)%FROUDE <= 0.5) THEN
         sigma = 1.0
      ELSE IF (ARrlink(J)%FROUDE >= 1.0) THEN
         sigma = 0.0
      ELSE
         sigma = 2.0 * (1.0 - ARrlink(J)%FROUDE)
      END IF

      !  --- get upstream-weighted area & hyd. radius based on damping factor
      !      (modified version of R. Dickinson's slope weighting)
      rho = 1.0
      IF (.NOT.isfull .AND. qlast > 0.0 .AND. h1 >= h2) rho = sigma
      awtd = a1 + (amid - a1) * rho
      rwtd = r1 + (rmid - r1) * rho

      !  --- determine how much inertial damping to apply
      IF (INertdamping == NO_DAMPING) THEN
         sigma = 1.0
      ELSE IF (INertdamping == FULL_DAMPING) THEN
         sigma = 0.0
      END IF

      !  --- use full inertial damping if closed conduit is surcharged
      IF (isfull .AND. .NOT.xsect_isopen(xsect%datatype)) sigma = 0.0

      !  --- compute terms of momentum eqn.:
      !  --- 1. friction slope term
      IF (xsect%datatype == FORCE_MAIN .AND. isfull) THEN
         dq1 = Dt * forcemain_getfricslope(J, abs(v), rmid)
      ELSE
         dq1 = Dt * COnduit(k)%roughfactor / (rwtd**1.33333) * abs(v)
      END IF

      !  --- 2. energy slope term
      dq2 = Dt * GRAVITY * awtd * (h2 - h1) / mlength
      !write(24,*) 'dynwave gravity ',dq2,GRAVITY,aWtd,h2,h1,mlength

      !  --- 3 & 4. inertial terms
      dq3 = 0.0
      dq4 = 0.0
      IF (sigma > 0.0) THEN
         dq3 = 2.0 * v * (amid - aold) * sigma
         dq4 = Dt * v * v * (a2 - a1) / mlength * sigma
      END IF

      !  --- 5. local losses term
      dq5 = 0.0
      IF (COnduit(k)%haslosses) dq5 = findlocallosses(J, a1, a2, amid, qlast) / 2.0 / mlength * Dt

      !  --- combine terms to find new conduit flow
      denom = 1.0 + dq1 + dq5
      q = (qoldb - dq2 + dq3 + dq4) / denom
      !write(24,*) 'dynwave getconduitflow ',qOldB,dq2,dq3,dq4,dq1,dq5

      !  --- compute derivative of flow w.r.t. head
      ARrlink(J)%dqdh = 1.0 / denom * GRAVITY * Dt * awtd / mlength * barrels ! (5.0.014 - LR)

      !  --- check if any flow limitation applies
      IF (q > 0.0) THEN
         !  --- open channels can't have more than full normal flow
         IF (isfull) THEN
            IF (xsect_isopen(xsect%datatype)) q = min(q, ARrlink(J)%qfull)
         END IF

         !  --- check for inlet controlled culvert flow                         ! (5.0.014 - LR)
         IF (.NOT.(xsect%culvertcode > 0 .AND. .NOT.isfull)) THEN
            ! (5.0.014 - LR)
            !           q = culvert_getInflow(j, q, h1)                                   ! (5.0.014
            ! - LR)
            !  --- check for normal flow limitation based on surface slope & Fr
            IF (y1 < ARrlink(J)%xsect%yfull .AND. &
                  & (ARrlink(J)%flowclass == SUBCRITICAL .OR. ARrlink(J)%flowclass == SUPCRITICAL))&
                  THEN
               q = checknormalflow(J, q, y1, y2, a1, r1)
            END IF
            ! (5.0.019 - LR)
         END IF
      END IF

      !  --- apply under-relaxation weighting between new & old flows
      !  --- do not allow change in flow direction without first being zero
      IF (STeps > 0) THEN
         q = (1.0 - OMega) * qlast + OMega * q
         IF (q * qlast < 0.0) q = 0.001 * sgn(q)
      END IF

      !  --- check if user-supplied flow limit applies
      IF (ARrlink(J)%qlimit > 0.0) THEN
         IF (abs(q) > ARrlink(J)%qlimit) q = sgn(q) * ARrlink(J)%qlimit
      END IF

      tf = link_setflapgate(J, n1, n2, q)
      !  --- check for reverse flow with closed flap gate
      IF (tf) q = 0.0
      ! (5.0.014 - LR)

      !  --- do not allow flow out of a dry node
      !      (as suggested by R. Dickinson)
      IF (q > FUDGE .AND. NOde(n1)%newdepth <= FUDGE) q = FUDGE
      IF (q < -FUDGE .AND. NOde(n2)%newdepth <= FUDGE) q = -FUDGE

      !  --- save new values of area, flow, depth, & volume
      COnduit(k)%a1 = amid
      COnduit(k)%q1 = q
      COnduit(k)%q2 = q
      ARrlink(J)%newdepth = min(ymid, xsect%yfull)
      amid = (a1 + a2) / 2.0
      amid = min(amid, xsect%afull)
      ARrlink(J)%newvolume = amid * link_getlength(J) * barrels ! (5.0.015 - LR)
      getconduitflow = REAL(q * barrels, KIND=KIND(getconduitflow))
      !write(24,*) 'dynwave getconduitflow ',q,barrels

      !nullify(xsect) !TODO: I think we need to do it here
   END FUNCTION getconduitflow


   ! =============================================================================

   FUNCTION getflowclass(J, Q, H1, H2, Y1, Y2)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   j  = conduit link index
      !            q  = current conduit flow (cfs)
      !            h1 = head at upstream end of conduit (ft)
      !            h2 = head at downstream end of conduit (ft)
      !            y1 = upstream flow depth in conduit (ft)
      !            y2 = downstream flow depth in conduit (ft)
      !   Output:  returns flow classification code
      !   Purpose: determines flow class for a conduit based on depths at each end.
      !
      USE consts
      USE enums
      USE headers
      USE modlink
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: getflowclass
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Q
      REAL(KIND=REAL64), INTENT(IN) :: H1
      REAL(KIND=REAL64), INTENT(IN) :: H2
      REAL(KIND=REAL64), INTENT(IN) :: Y1
      REAL(KIND=REAL64), INTENT(IN) :: Y2
      !
      ! Local variable declarations
      !
      INTEGER :: flowclass, n1, n2
      REAL(KIND=REAL64) :: ycmax, ycmin, z1, z2
      !
      ! End of declarations
      !

      !  indexes of upstrm/downstrm nodes
      !  flow classification code
      !  min/max critical depths (ft)

      !  --- get upstream & downstream node indexes
      n1 = ARrlink(J)%node1 !  offsets of conduit inverts (ft)
      n2 = ARrlink(J)%node2

      !  --- get upstream & downstream conduit invert offsets
      z1 = ARrlink(J)%offset1
      z2 = ARrlink(J)%offset2

      !  --- base offset of an outfall conduit on outfall's depth
      IF (NOde(n1)%datatype == E_OUTFALL) z1 = max(0.0_REAL64, (z1 - NOde(n1)%newdepth))
      IF (NOde(n2)%datatype == E_OUTFALL) z2 = max(0.0_REAL64, (z2 - NOde(n2)%newdepth))

      !  --- default class is SUBCRITICAL
      flowclass = SUBCRITICAL
      FAsnh = 1.0

      !  --- case where both ends of conduit are wet
      IF (Y1 > FUDGE .AND. Y2 > FUDGE) THEN
         IF (Q < 0.0) THEN
            !  --- upstream end at critical depth if flow depth is
            !      below conduit's critical depth and an upstream
            !      conduit offset exists
            IF (z1 > 0.0) THEN
               NOrmaldepth = link_getynorm(J, abs(Q))
               CRiticaldepth = link_getycrit(J, abs(Q))
               ycmin = min(NOrmaldepth, CRiticaldepth)
               IF (Y1 < ycmin) flowclass = UP_CRITICAL
            END IF
            !  --- case of normal direction flow
            !  --- downstream end at smaller of critical and normal depth
            !      if downstream flow depth below this and a downstream
            !      conduit offset exists
         ELSE IF (z2 > 0.0) THEN
            NOrmaldepth = link_getynorm(J, abs(Q))
            CRiticaldepth = link_getycrit(J, abs(Q))
            ycmin = min(NOrmaldepth, CRiticaldepth)
            ycmax = max(NOrmaldepth, CRiticaldepth)
            IF (Y2 < ycmin) THEN
               flowclass = DN_CRITICAL
            ELSE IF (Y2 < ycmax) THEN
               IF (ycmax - ycmin < FUDGE) THEN
                  FAsnh = 0.0
               ELSE
                  FAsnh = (ycmax - Y2) / (ycmax - ycmin)
               END IF
            END IF
         END IF
         !  --- case where no flow at either end of conduit
      ELSE IF (Y1 <= FUDGE .AND. Y2 <= FUDGE) THEN
         flowclass = DRY
         !  --- case where downstream end of pipe is wet, upstream dry
      ELSE IF (Y2 > FUDGE) THEN
         !  --- flow classification is UP_DRY if downstream head <
         !      invert of upstream end of conduit
         IF (H2 < NOde(n1)%invertelev + ARrlink(J)%offset1) THEN
            flowclass = UP_DRY
            !  --- otherwise, the downstream head will be >= upstream
            !      conduit invert creating a flow reversal and upstream end
            !      should be at critical depth, providing that an upstream
            !      offset exists (otherwise subcritical condition is maintained)
         ELSE IF (z1 > 0.0) THEN
            NOrmaldepth = link_getynorm(J, abs(Q))
            CRiticaldepth = link_getycrit(J, abs(Q))
            flowclass = UP_CRITICAL
         END IF
         !  --- case where upstream end of pipe is wet, downstream dry
         !  --- flow classification is DN_DRY if upstream head <
         !      invert of downstream end of conduit
      ELSE IF (H1 < NOde(n2)%invertelev + ARrlink(J)%offset2) THEN
         flowclass = DN_DRY
         !  --- otherwise flow at downstream end should be at critical depth
         !      providing that a downstream offset exists (otherwise
         !      subcritical condition is maintained)
      ELSE IF (z2 > 0.0) THEN
         NOrmaldepth = link_getynorm(J, abs(Q))
         CRiticaldepth = link_getycrit(J, abs(Q))
         flowclass = DN_CRITICAL
      END IF
      getflowclass = flowclass
   END FUNCTION getflowclass


   ! =============================================================================

   SUBROUTINE findsurfarea(J, Alength, H1, H2, Y1, Y2)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   j  = conduit link index
      !            q  = current conduit flow (cfs)
      !            aLength = conduit aLength (ft)
      !            h1 = head at upstream end of conduit (ft)
      !            h2 = head at downstream end of conduit (ft)
      !            y1 = upstream flow depth (ft)
      !            y2 = downstream flow depth (ft)
      !   Output:  updated values of h1, h2, y1, & y2
      !   Purpose: assigns surface area of conduit to its up and downstream nodes.
      !
      USE consts
      USE enums
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Alength
      REAL(KIND=REAL64), INTENT(INOUT) :: H1
      REAL(KIND=REAL64), INTENT(INOUT) :: H2
      REAL(KIND=REAL64), INTENT(INOUT) :: Y1
      REAL(KIND=REAL64), INTENT(INOUT) :: Y2
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: flowdepth1, flowdepth2, flowdepthmid, surfarea1, surfarea2, width1, &
            width2, &
            & widthmid
      INTEGER :: n1, n2
      TYPE(txsect), POINTER :: xsect
      !
      ! End of declarations
      !

      !  indexes of upstrm/downstrm nodes
      !  flow depth at upstrm end (ft)
      !  flow depth at downstrm end (ft)
      !  flow depth at midpt. (ft)
      !  top width at upstrm end (ft)
      !  top width at downstrm end (ft)
      !  top width at midpt. (ft)
      !  surface area at upstream node (ft2)
      !   TXsect* xsect = &arrLink(j).xsect
      xsect => ARrlink(J)%xsect !  surface area st downstrm node (ft2)

      surfarea1 = 0.0
      surfarea2 = 0.0

      !  --- get node indexes & current flow depths
      n1 = ARrlink(J)%node1
      n2 = ARrlink(J)%node2
      flowdepth1 = Y1
      flowdepth2 = Y2

      !  --- add conduit's surface area to its end nodes depending on flow class
      SELECT CASE (ARrlink(J)%flowclass)
      CASE (SUBCRITICAL)
         flowdepthmid = 0.5 * (flowdepth1 + flowdepth2)
         IF (flowdepthmid < FUDGE) flowdepthmid = FUDGE
         width1 = getwidth(xsect, flowdepth1)
         width2 = getwidth(xsect, flowdepth2)
         widthmid = getwidth(xsect, flowdepthmid)
         surfarea1 = (width1 + widthmid) * Alength / 4.0
         surfarea2 = (widthmid + width2) * Alength / 4.0 * FAsnh
         !break

      CASE (UP_CRITICAL)
         flowdepth1 = CRiticaldepth
         IF (NOrmaldepth < CRiticaldepth) flowdepth1 = NOrmaldepth
         flowdepth1 = max(flowdepth1, FUDGE) ! (5.0.022 - LR)
         H1 = NOde(n1)%invertelev + ARrlink(J)%offset1 + flowdepth1
         flowdepthmid = 0.5 * (flowdepth1 + flowdepth2)
         IF (flowdepthmid < FUDGE) flowdepthmid = FUDGE
         width2 = getwidth(xsect, flowdepth2)
         widthmid = getwidth(xsect, flowdepthmid)
         surfarea2 = (widthmid + width2) * Alength * 0.5
         !break

      CASE (DN_CRITICAL)
         flowdepth2 = CRiticaldepth
         IF (NOrmaldepth < CRiticaldepth) flowdepth2 = NOrmaldepth
         flowdepth2 = max(flowdepth2, FUDGE) ! (5.0.022 - LR)
         H2 = NOde(n2)%invertelev + ARrlink(J)%offset2 + flowdepth2
         width1 = getwidth(xsect, flowdepth1)
         flowdepthmid = 0.5 * (flowdepth1 + flowdepth2)
         IF (flowdepthmid < FUDGE) flowdepthmid = FUDGE
         widthmid = getwidth(xsect, flowdepthmid)
         surfarea1 = (width1 + widthmid) * Alength * 0.5
         !break

      CASE (UP_DRY)
         flowdepth1 = FUDGE
         flowdepthmid = 0.5 * (flowdepth1 + flowdepth2)
         IF (flowdepthmid < FUDGE) flowdepthmid = FUDGE
         width1 = getwidth(xsect, flowdepth1)
         width2 = getwidth(xsect, flowdepth2)
         widthmid = getwidth(xsect, flowdepthmid)

         !  --- assign avg. surface area of downstream half of conduit
         !      to the downstream node
         surfarea2 = (widthmid + width2) * Alength / 4.0

         !  --- if there is no free-fall at upstream end, assign the
         !      upstream node the avg. surface area of the upstream half
         IF (ARrlink(J)%offset1 <= 0.0) surfarea1 = (width1 + widthmid) * Alength / 4.0
         !break

      CASE (DN_DRY)
         flowdepth2 = FUDGE
         flowdepthmid = 0.5 * (flowdepth1 + flowdepth2)
         IF (flowdepthmid < FUDGE) flowdepthmid = FUDGE
         width1 = getwidth(xsect, flowdepth1)
         width2 = getwidth(xsect, flowdepth2)
         widthmid = getwidth(xsect, flowdepthmid)

         !  --- assign avg. surface area of upstream half of conduit
         !      to the upstream node
         surfarea1 = (widthmid + width1) * Alength / 4.0

         !  --- if there is no free-fall at downstream end, assign the
         !      downstream node the avg. surface area of the downstream half
         IF (ARrlink(J)%offset2 <= 0.0) surfarea2 = (width2 + widthmid) * Alength / 4.0
         !break

      CASE (DRY)
         surfarea1 = FUDGE * Alength / 2.0
         surfarea2 = surfarea1
         !break
      END SELECT
      XLink(J)%surfarea1 = surfarea1
      XLink(J)%surfarea2 = surfarea2
      Y1 = flowdepth1
      Y2 = flowdepth2
   END SUBROUTINE findsurfarea


   ! =============================================================================

   FUNCTION findlocallosses(J, A1, A2, Amid, Q)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   j    = link index
      !            a1   = upstream area (ft2)
      !            a2   = downstream area (ft2)
      !            aMid = midpoint area (ft2)
      !            q    = flow rate (cfs)
      !   Output:  returns local losses (ft/sec)
      !   Purpose: computes local losses term of momentum equation.
      !
      USE consts
      USE enums
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: findlocallosses
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: A1
      REAL(KIND=REAL64), INTENT(IN) :: A2
      REAL(KIND=REAL64), INTENT(IN) :: Amid
      REAL(KIND=REAL64), INTENT(IN) :: Q
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: losses, mq
      !
      ! End of declarations
      !
      losses = 0.0
      mq = abs(Q)
      IF (A1 > FUDGE) losses = losses + ARrlink(J)%clossinlet * (mq / A1)
      IF (A2 > FUDGE) losses = losses + ARrlink(J)%clossoutlet * (mq / A2)
      IF (Amid > FUDGE) losses = losses + ARrlink(J)%clossavg * (mq / Amid)
      findlocallosses = REAL(losses, KIND=KIND(findlocallosses))
   END FUNCTION findlocallosses


   ! =============================================================================

   FUNCTION getwidth(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   xsect = ptr. to conduit cross section
      !            y     = flow depth (ft)
      !   Output:  returns top width (ft)
      !   Purpose: computes top width of flow surface in conduit.
      !
      USE consts
      USE enums
      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getwidth
      TYPE(txsect), INTENT(IN) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: ym, ynorm
      !
      ! End of declarations
      !
      ym = Y
      ynorm = ym / Xsect%yfull
      !   if ( yNorm < 0.04 ) y = 0.04*xsect->yFull                                 ! (5.0.015 - LR)
      IF (ynorm > 0.96 .AND. .NOT.xsect_isopen(Xsect%datatype)) ym = 0.96 * Xsect%yfull
      getwidth = xsect_getwofy(Xsect, ym)
   END FUNCTION getwidth


   ! =============================================================================

   FUNCTION getarea(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   xsect = ptr. to conduit cross section
      !            y     = flow depth (ft)
      !   Output:  returns flow area (ft2)
      !   Purpose: computes area of flow cross-section in a conduit.
      !
      USE consts
      USE enums
      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getarea
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: ym
      !
      ! End of declarations
      !
      ym = Y
      ym = min(ym, Xsect%yfull)
      getarea = REAL(xsect_getaofy(Xsect, ym), KIND=KIND(getarea))
   END FUNCTION getarea


   ! =============================================================================

   FUNCTION gethydrad(Xsect, Y)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   xsect = ptr. to conduit cross section
      !            y     = flow depth (ft)
      !   Output:  returns hydraulic radius (ft)
      !   Purpose: computes hydraulic radius of flow cross-section in a conduit.
      !
      USE consts
      USE enums
      USE headers
      USE modxsect
      !
      ! Function and Dummy argument declarations
      !
      REAL :: gethydrad
      TYPE(txsect), INTENT(INOUT) :: Xsect
      REAL(KIND=REAL64), INTENT(IN) :: Y
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: ym
      !
      ! End of declarations
      !
      ym = Y
      ym = min(ym, Xsect%yfull)
      gethydrad = xsect_getrofy(Xsect, ym)
   END FUNCTION gethydrad


   ! =============================================================================

   ! !   This function was removed for release 5.0.014.  ! !                      ! (5.0.014 - LR)
   ! double checkFlapGate(int j, int n1, int n2, double q)                        ! (5.0.014 - LR)

   ! =============================================================================

   !   =====  This function was completely re-written for release 5.0.019  =====  ! (5.0.019 - LR)

   FUNCTION checknormalflow(J, Q, Y1, Y2, A1, R1)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   j = link index
      !            q = link flow found from dynamic wave equations (cfs)
      !            y1 = flow depth at upstream end (ft)
      !            y2 = flow depth at downstream end (ft)
      !            a1 = flow area at upstream end (ft2)
      !            r1 = hyd. radius at upstream end (ft)
      !   Output:  returns modifed flow in link (cfs)
      !   Purpose: checks if flow in link should be replaced by normal flow.
      !
      USE consts
      USE enums
      USE headers
      USE modlink
      !
      ! Function and Dummy argument declarations
      !
      REAL :: checknormalflow
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Q
      REAL(KIND=REAL64), INTENT(IN) :: Y1
      REAL(KIND=REAL64), INTENT(IN) :: Y2
      REAL(KIND=REAL64), INTENT(IN) :: A1
      REAL(KIND=REAL64), INTENT(IN) :: R1
      !
      ! Local variable declarations
      !
      LOGICAL :: check, hasoutfall
      REAL(KIND=REAL64) :: f1, qnorm
      INTEGER :: k, n1, n2
      !
      ! End of declarations
      !
      check = .FALSE.
      k = ARrlink(J)%subindex
      n1 = ARrlink(J)%node1
      n2 = ARrlink(J)%node2
      IF (NOde(n1)%datatype == E_OUTFALL .OR. NOde(n2)%datatype == E_OUTFALL) THEN
         hasoutfall = .TRUE.
      ELSE
         hasoutfall = .FALSE.
      END IF

      IF (NOde(n1)%datatype == E_OUTFALL .OR. NOde(n2)%datatype == E_OUTFALL) THEN
         hasoutfall = .TRUE.
      ELSE
         hasoutfall = .FALSE.
      END IF

      !  --- check if water surface slope < conduit slope
      IF (NOrmalflowltd == SLOPE .OR. NOrmalflowltd == BOTH .OR. hasoutfall) THEN
         IF (Y1 < Y2) check = .TRUE.
      END IF

      !  --- check if Fr >= 1.0 at upstream end of conduit
      IF (.NOT.check .AND. (NOrmalflowltd == FROUDE .OR. NOrmalflowltd == BOTH) .AND. &
            & .NOT.hasoutfall) THEN
         IF (Y1 > FUDGE .AND. Y2 > FUDGE) THEN
            f1 = link_getfroude(J, Q / A1, Y1)
            IF (f1 >= 1.0) check = .TRUE.
         END IF
      END IF

      !  --- check if normal flow < dynamic flow
      IF (check) THEN
         qnorm = COnduit(k)%beta * A1 * (R1**(2.0 / 3.0))
         checknormalflow = REAL(min(Q, qnorm), KIND=KIND(checknormalflow))
      ELSE
         checknormalflow = REAL(Q, KIND=KIND(checknormalflow))
      END IF
   END FUNCTION checknormalflow


   ! =============================================================================

   SUBROUTINE setnodedepth(I, Dt)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   i  = node index
      !            dt = time step (sec)
      !   Output:  none
      !   Purpose: sets depth at non-outfall node after current time step.
      !
      USE consts
      USE enums
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: I
      REAL(KIND=REAL64), INTENT(IN) :: Dt
      !
      ! Local variable declarations
      !
      LOGICAL :: canpond, isponded
      REAL(KIND=REAL64) :: corr, denom, dq, dv, dy, f, surfarea, ycrown, ylast, ymax, ynew, yold
      REAL(KIND=REAL64), EXTERNAL :: node_getlosses, node_getvolume
      !
      ! End of declarations
      !
      !  TRUE if node can pond overflows
      !  TRUE if node is currently ponded     ! (5.0.016 - LR)
      !  inflow minus outflow at node (cfs)
      !  change in node volume (ft3)
      !  change in node depth (ft)
      !  max. depth at node (ft)
      !  node depth at previous time step (ft)
      !  previous node depth (ft)
      !  new node depth (ft)
      !  depth to node crown (ft)
      !  node surface area (ft2)
      !  denominator term
      !  correction factor

      !  relative surcharge depth
      !TODO: this is for .NET compile

      !  --- see if node can pond water above it
      IF (ALlowponding .AND. NOde(I)%pondedarea > 0.0) THEN
         !TODO: this is for .NET compile
         canpond = .TRUE.
      ELSE
         canpond = .FALSE.
      END IF
      IF (canpond .AND. NOde(I)%newdepth > NOde(I)%fulldepth) THEN ! (5.0.016 - LR)
         isponded = .TRUE.
      ELSE
         isponded = .FALSE.
      END IF

      !  --- initialize values
      ycrown = NOde(I)%crownelev - NOde(I)%invertelev
      yold = NOde(I)%olddepth
      ylast = NOde(I)%newdepth
      NOde(I)%overflow = 0.0
      surfarea = XNode(I)%newsurfarea

      !  --- determine average net flow volume into node over the time step
      dq = NOde(I)%inflow - NOde(I)%outflow
      dv = 0.5 * (NOde(I)%oldnetinflow + dq) * Dt - node_getlosses(I, Dt) ! (5.0.019 - LR)

      !  --- if node not surcharged, base depth change on surface area
      IF (ylast <= ycrown .OR. NOde(I)%datatype == E_STORAGE .OR. isponded) THEN ! (5.0.016 - LR)
         dy = dv / surfarea
         XNode(I)%oldsurfarea = XNode(I)%newsurfarea
         IF (.NOT.isponded) XNode(I)%oldsurfarea = XNode(I)%newsurfarea ! (5.0.019 - LR)
         ynew = yold + dy

         !  --- apply under-relaxation to new depth estimate
         IF (STeps > 0) ynew = (1.0 - OMega) * ylast + OMega * ynew

         !  --- don't allow a ponded node to drop much below full depth         ! (5.0.019 - LR)
         ! (5.0.019 - LR)
         IF (isponded .AND. ynew < NOde(I)%fulldepth) ynew = NOde(I)%fulldepth - FUDGE
         ! (5.0.019 - LR)
      ELSE
         !  --- if node surcharged, base depth change on dqdh
         !      NOTE: depth change is w.r.t depth from previous
         !      iteration also, do not apply under-relaxation.

         !  --- apply correction factor for upstream terminal nodes
         corr = 1.0
         IF (NOde(I)%degree < 0) corr = 0.6

         !  --- allow surface area from last non-surcharged condition
         !      to influence dqdh if depth close to crown depth
         denom = XNode(I)%sumdqdh
         IF (ylast < 1.25 * ycrown) THEN
            f = (ylast - ycrown) / ycrown
            denom = denom + (XNode(I)%oldsurfarea / Dt - XNode(I)%sumdqdh) * exp(-15.0 * f)
         END IF

         !  --- compute new estimate of node depth
         IF (abs(denom - 0.0) < tiny(1.0)) THEN
            dy = 0.0
         ELSE
            dy = corr * dq / denom
         END IF
         ynew = ylast + dy
         IF (ynew < ycrown) ynew = ycrown - FUDGE

         !  --- don't allow a ponded node to rise much above full depth         ! (5.0.019 - LR)
         ! (5.0.019 - LR)
         IF (canpond .AND. ynew > NOde(I)%fulldepth) ynew = NOde(I)%fulldepth + FUDGE
         ! (5.0.019 - LR)
      END IF

      !  --- depth cannot be negative
      IF (ynew < 0) ynew = 0.0

      !  --- determine max. non-flooded depth
      ymax = NOde(I)%fulldepth
      IF (.NOT.canpond) ymax = ymax + NOde(I)%surdepth

      !  --- find flooded depth & volume
      IF (ynew > ymax) THEN ! (5.0.019 - LR)
         ynew = getfloodeddepth(I, canpond, dv, ynew, ymax, Dt) ! (5.0.014 - LR)
      ELSE
         NOde(I)%newvolume = node_getvolume(I, ynew)
      END IF

      ! !   Computation of dy/dt moved to here  ! !                                  ! (5.0.017 -
      ! LR)
      !  --- compute change in depth w.r.t. time
      XNode(I)%dydt = abs(ynew - yold) / Dt

      !  --- save new depth for node
      NOde(I)%newdepth = ynew
   END SUBROUTINE setnodedepth


   ! =============================================================================

   !   =====  This function was completely re-written for release 5.0.019  =====  ! (5.0.019 - LR)

   FUNCTION getfloodeddepth(I, Canpond, Dv, Ynew, Ymax, Dt)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   i  = node index
      !            canPond = TRUE if water can pond over node
      !            isPonded = TRUE if water is currently ponded
      !            dV = change in volume over time step (ft3)
      !            yNew = current depth at node (ft)
      !            yMax = max. depth at node before ponding (ft)
      !            dt = time step (sec)
      !   Output:  returns depth at node when flooded (ft)
      !   Purpose: computes depth, volume and overflow for a flooded node.
      !
      USE consts
      USE enums
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getfloodeddepth
      INTEGER, INTENT(IN) :: I
      LOGICAL, INTENT(IN) :: Canpond
      REAL(KIND=REAL64), INTENT(IN) :: Dv
      REAL(KIND=REAL64), INTENT(IN) :: Ynew
      REAL(KIND=REAL64), INTENT(IN) :: Ymax
      REAL(KIND=REAL64), INTENT(IN) :: Dt
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: mynew
      !
      ! End of declarations
      !
      mynew = Ynew

      IF (.NOT.Canpond) THEN
         NOde(I)%overflow = Dv / Dt
         NOde(I)%newvolume = NOde(I)%fullvolume
         mynew = Ymax
      ELSE
         NOde(I)%newvolume = max((NOde(I)%oldvolume + Dv), NOde(I)%fullvolume)
         NOde(I)%overflow = (NOde(I)%newvolume - max(NOde(I)%oldvolume, NOde(I)%fullvolume)) / Dt
      END IF
      IF (NOde(I)%overflow < FUDGE) NOde(I)%overflow = 0.0

      getfloodeddepth = REAL(mynew, KIND=KIND(getfloodeddepth))
   END FUNCTION getfloodeddepth


   ! =============================================================================

   FUNCTION getvariablestep(Maxstep)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   maxStep = user-supplied max. time step (sec)
      !   Output:  returns time step (sec)
      !   Purpose: finds time step that satisfies stability criterion but
      !            is no greater than the user-supplied max. time step.
      !

      !
      ! Function and Dummy argument declarations
      !
      REAL :: getvariablestep
      REAL(KIND=REAL64), INTENT(IN) :: Maxstep
      !
      ! Local variable declarations
      !
      INTEGER :: minlink = -1, minnode = -1
      REAL(KIND=REAL64) :: tmin, tminlink, tminnode
      !
      ! End of declarations
      !
      !  index of link w/ min. time step
      !  index of node w/ min. time step
      !  allowable time step (sec)
      !  allowable time step for links (sec)

      !  --- find stable time step for links & then nodes
      tmin = Maxstep !  allowable time step for nodes (sec)
      tminlink = getlinkstep(tmin, minlink)
      tminnode = getnodestep(tminlink, minnode)

      !  --- use smaller of the link and node time step
      tmin = tminlink
      IF (tminnode < tmin) THEN
         tmin = tminnode
         minlink = -1
      END IF

      !  --- update count of times the minimum node or link was critical
      !call stats_updateCriticalTimeCount(minNode, minLink)

      !  --- don't let time step go below an absolute minimum
      IF (tmin < MINTIMESTEP) tmin = MINTIMESTEP

      getvariablestep = REAL(tmin, KIND=KIND(getvariablestep))
   END FUNCTION getvariablestep


   ! =============================================================================

   FUNCTION getlinkstep(Tmin, Minlink)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   tMin = critical time step found so far (sec)
      !   Output:  minLink = index of link with critical time step
      !            returns critical time step (sec)
      !   Purpose: finds critical time step for conduits based on Courant criterion.
      !
      USE consts
      USE enums
      USE headers
      USE modlink
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getlinkstep
      REAL(KIND=REAL64), INTENT(IN) :: Tmin
      INTEGER, INTENT(INOUT) :: Minlink
      !
      ! Local variable declarations
      !
      INTEGER :: i, k
      REAL(KIND=REAL64) :: mtlink, q, t
      !
      ! End of declarations
      !

      !  link index
      !  conduit index
      !  conduit flow (cfs)
      !  time step (sec)
      mtlink = Tmin !  critical link time step (sec)
      !  --- examine each conduit link
      DO i = 1, NObjects(LINK)
         IF (ARrlink(i)%datatype == E_CONDUIT) THEN
            !  --- skip conduits with negligible flow, area or Fr
            k = ARrlink(i)%subindex
            q = abs(ARrlink(i)%newflow) / COnduit(k)%barrels
            IF (q <= 0.05 * ARrlink(i)%qfull .OR. COnduit(k)%a1 <= FUDGE .OR. ARrlink(i)%FROUDE <= &
                  0.01) THEN
               CYCLE
            END IF

            !  --- compute time step to satisfy Courant condition
            t = ARrlink(i)%newvolume / COnduit(k)%barrels / q
            t = t * COnduit(k)%modlength / link_getlength(i) ! (5.0.015 - LR)
            t = t * ARrlink(i)%FROUDE / (1.0 + ARrlink(i)%FROUDE) * COurantfactor

            !  --- update critical link time step
            IF (t < mtlink) THEN
               mtlink = t
               Minlink = i
            END IF
         END IF
      END DO

      getlinkstep = REAL(mtlink, KIND=KIND(getlinkstep))
   END FUNCTION getlinkstep


   ! =============================================================================

   FUNCTION getnodestep(Tmin, Minnode)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   tMin = critical time step found so far (sec)
      !   Output:  minNode = index of node with critical time step
      !            returns critical time step (sec)
      !   Purpose: finds critical time step for nodes based on max. allowable
      !            projected change in depth.
      !

      USE consts
      USE enums
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: getnodestep
      REAL(KIND=REAL64), INTENT(IN) :: Tmin
      INTEGER, INTENT(INOUT) :: Minnode
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dydt, maxdepth, mtnode, t1
      INTEGER :: i
      !
      ! End of declarations
      !
      !  node index
      !  max. depth allowed at node (ft)
      !  change in depth per unit time (ft/sec)
      !  time needed to reach depth limit (sec)
      mtnode = Tmin !  critical node time step (sec)

      !  --- find smallest time so that estimated change in nodal depth
      !      does not exceed safety factor * maxdepth
      DO i = 0, NObjects(E_NODE)
         !  --- see if node can be skipped
         IF (NOde(i)%datatype == E_OUTFALL) CYCLE
         IF (NOde(i)%newdepth <= FUDGE) CYCLE
         IF (NOde(i)%newdepth + FUDGE >= NOde(i)%crownelev - NOde(i)%invertelev) CYCLE

         !  --- define max. allowable depth change using crown elevation
         maxdepth = (NOde(i)%crownelev - NOde(i)%invertelev) * 0.25
         IF (maxdepth < FUDGE) CYCLE
         dydt = XNode(i)%dydt
         IF (dydt < FUDGE) CYCLE

         !  --- compute time to reach max. depth & compare with critical time
         t1 = maxdepth / dydt
         IF (t1 < mtnode) THEN
            mtnode = t1
            Minnode = i
         END IF
      END DO
      getnodestep = REAL(mtnode, KIND=KIND(getnodestep))
   END FUNCTION getnodestep


   ! =============================================================================

   SUBROUTINE checkcapacity(J)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !   Input:   j = link index
      !   Output:  none
      !   Purpose: determines if a conduit link is capacity limited.
      !
      USE consts
      USE enums
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: h1, h2
      INTEGER :: k, n1, n2
      !
      ! End of declarations
      !

      !  ---- check only conduit links
      IF (ARrlink(J)%datatype/=E_CONDUIT) RETURN

      !  --- check that upstream end is full
      k = ARrlink(J)%subindex
      COnduit(k)%capacitylimited = .FALSE.
      IF (COnduit(k)%a1 >= ARrlink(J)%xsect%afull) THEN
         !  --- check if HGL slope > conduit slope
         n1 = ARrlink(J)%node1
         n2 = ARrlink(J)%node2
         h1 = NOde(n1)%newdepth + NOde(n1)%invertelev
         h2 = NOde(n2)%newdepth + NOde(n2)%invertelev
         IF ((h1 - h2) > abs(COnduit(k)%SLOPE) * COnduit(k)%clength) COnduit(k) &
               & %capacitylimited = .TRUE. ! (5.0.018 - LR)
      END IF
   END SUBROUTINE checkcapacity

END MODULE dynwave
