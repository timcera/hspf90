!-----------------------------------------------------------------------------
!   flowrout.c
!
!   Project:  EPA SWMM5
!   Version:  5.0
!   Date:     6/19/07   (Build 5.0.010)
!             2/4/08    (Build 5.0.012)
!             3/11/08   (Build 5.0.013)
!             1/21/09   (Build 5.0.014)
!             4/10/09   (Build 5.0.015)
!             07/30/10  (Build 5.0.019)
!             09/30/10  (Build 5.0.021)
!   Author:   L. Rossman
!
!   Flow routing functions.
!
!   Note: The Link offset properties z1 and z2 have been renamed to
!         offset1 and offset2 for build 5.0.012.
!-----------------------------------------------------------------------------
!#include <stdlib.h>
!#include <math.h>
!#include "headers.h"

!-----------------------------------------------------------------------------
!  Constants
!-----------------------------------------------------------------------------
!real(kind=REAL64), parameter :: OMEGA_FLOW   = 0.55    ! under-relaxation parameter
!integer, parameter ::  MAXITER = 10      ! max. iterations for storage updating
!real(kind=REAL64), parameter :: STOPTOL = 0.005   ! storage updating stopping tolerance

!-----------------------------------------------------------------------------
!  External functions (declared in funcs.h)
!-----------------------------------------------------------------------------
!  flowrout_init            (called by routing_open)
!  flowrout_close           (called by routing_close)
!  flowrout_getRoutingStep  (called routing_getRoutingStep)
!  flowrout_execute         (called routing_execute)

!-----------------------------------------------------------------------------
!  Local functions
!-----------------------------------------------------------------------------
!static void   initLinkDepths(void);
!static void   initNodeDepths(void);
!static void   initNodes(void);
!static void   initLinks(void);
!static void   validateTreeLayout(void);
!static void   validateGeneralLayout(void);
!static void   updateStorageState(int i, int j, int links[], double dt);
!static double getStorageOutflow(int node, int j, int links[], double dt);
!static double getLinkInflow(int link, double dt);
!static void   setNewNodeState(int node, double dt);
!static void   setNewLinkState(int link);
!static void   updateNodeDepth(int node, double y);
!static int    steadyflow_execute(int link, double* qin, double* qout);
!

!=============================================================================

SUBROUTINE flowrout_init(Routingmodel)
   !
   !  Input:   routingModel = routing model code
   !  Output:  none
   !  Purpose: initializes flow routing system.
   !
   USE consts
   USE enums
   USE headers
   USE dynwave
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Routingmodel
   EXTERNAL initlinkdepths, initlinks, initnodedepths, initnodes, validategenerallayout, &
         & validatetreelayout
   !
   ! End of declarations
   !
   ! --- initialize for dynamic wave routing
   IF (Routingmodel == DW) THEN
      ! --- check for valid conveyance network layout
      CALL validategenerallayout()
      CALL dynwave_init()

      ! --- initialize node & link depths if not using a hotstart file
      IF (FHotstart1%mode == NO_FILE) THEN
         CALL initnodedepths()
         CALL initlinkdepths()
      END IF
   ELSE ! --- validate network layout for kinematic wave routing
      CALL validatetreelayout()
   END IF
   ! --- initialize node & link volumes
   CALL initnodes()
   CALL initlinks()
END SUBROUTINE flowrout_init


!=============================================================================

SUBROUTINE flowrout_close(Routingmodel)
   !
   !  Input:   routingModel = routing method code
   !  Output:  none
   !  Purpose: closes down routing method used.
   !
   USE consts
   USE enums
   USE headers
   USE dynwave
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Routingmodel
   !
   ! End of declarations
   !
   IF (Routingmodel == DW) CALL dynwave_close()
END SUBROUTINE flowrout_close


!=============================================================================

FUNCTION flowrout_getroutingstep(Routingmodel, Fixedstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   routingModel = type of routing method used
   !           fixedStep = user-assigned max. routing step (sec)
   !  Output:  returns adjusted value of routing time step (sec)
   !  Purpose: finds variable time step for dynamic wave routing.
   !
   USE consts
   USE enums
   USE headers
   USE dynwave
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: flowrout_getroutingstep
   INTEGER, INTENT(IN) :: Routingmodel
   REAL(KIND=REAL64), INTENT(IN) :: Fixedstep
   !
   ! End of declarations
   !

   IF (Routingmodel == DW) THEN
      flowrout_getroutingstep = dynwave_getroutingstep(Fixedstep)
   ELSE
      flowrout_getroutingstep = REAL(Fixedstep, KIND=KIND(flowrout_getroutingstep))
   END IF
END FUNCTION flowrout_getroutingstep


!=============================================================================

FUNCTION flowrout_execute(Nl, Links, Routingmodel, Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   links = array of link indexes in topo-sorted order
   !           routingModel = type of routing method used
   !           tStep = routing time step (sec)
   !  Output:  returns number of computational mSteps taken
   !  Purpose: routes flow through conveyance network over current time step.
   !
   USE consts
   USE enums
   USE headers
   USE dynwave
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nl
   INTEGER :: flowrout_execute
   INTEGER, INTENT(IN), DIMENSION(Nl) :: Links
   INTEGER, INTENT(IN) :: Routingmodel
   REAL(KIND=REAL64), INTENT(IN) :: Tstep
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64), EXTERNAL :: getlinkinflow
   INTEGER :: i, j, n1
   REAL(KIND=REAL64) :: msteps, qin, qout
   !
   ! End of declarations
   !
   ! upstream node of link
   ! link inflow (cfs)
   ! link outflow (cfs)

   !!  The code below was modified to initialize overflows.  !!               !(5.0.012 - LR)
   ! --- set overflows to drain any ponded water
   IF (ERrorcode/=0) THEN ! computational step count
      flowrout_execute = 0
      RETURN
   END IF
   DO j = 1, NObjects(E_NODE)
      NOde(j)%updated = .FALSE.
      NOde(j)%overflow = 0.0
      IF (NOde(j)%datatype/=E_STORAGE .AND. NOde(j)%newvolume > NOde(j)%fullvolume) NOde(j) &
            & %overflow = (NOde(j)%newvolume - NOde(j)%fullvolume) / Tstep
   END DO
   !!  End of modified code.  !!                                              !(5.0.012 - LR)

   !write(24,*) 'in flowrout_execute 2',links
   ! --- execute dynamic wave routing if called for
   IF (Routingmodel == DW) THEN
      msteps = dynwave_execute(Links, Tstep)
      flowrout_execute = int(msteps)
      RETURN
   END IF

   ! --- otherwise examine each link, moving from upstream to downstream
   msteps = 0.0
   DO i = 1, NObjects(LINK)
      ! --- see if upstream node is a storage unit whose state needs updating
      j = Links(i)
      n1 = ARrlink(j)%node1
      !if ( Node(n1)%datatype == E_STORAGE ) call updateStorageState(n1, i, links, tStep)

      ! --- retrieve inflow at upstream end of link
      qin = getlinkinflow(j, Tstep)

      ! route flow through link
      IF (Routingmodel == SF) THEN
         !mSteps = mSteps + steadyflow_execute(j, qin, qout) !&qin, &qout)
         !mSteps = mSteps + kinwave_execute(j, qin, qout, tStep) !&qin, &qout, tStep)
      END IF
      ARrlink(j)%newflow = qout

      ! adjust outflow at upstream node and inflow at downstream node
      NOde(ARrlink(j)%node1)%outflow = NOde(ARrlink(j)%node1)%outflow + qin
      NOde(ARrlink(j)%node2)%inflow = NOde(ARrlink(j)%node2)%inflow + qout
      !write(24,*) 'flowrout NODE INFLOW ',j,Node( arrLink(j)%node2 )%inflow,qout
   END DO
   IF (NObjects(LINK) > 0) msteps = msteps / NObjects(LINK)

   ! --- update state of each non-updated node and link
   DO j = 1, NObjects(E_NODE)
      !call setNewNodeState(j, tStep)
   END DO
   DO j = 1, NObjects(LINK)
      !call setNewLinkState(j)
   END DO
   flowrout_execute = int(msteps + 0.5)
   !return (int)(mSteps+0.5)
END FUNCTION flowrout_execute


!=============================================================================
SUBROUTINE validatetreelayout()
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: validates tree-like conveyance system layout used for Steady
   !           and Kinematic Wave flow routing
   !
   USE consts
   USE enums
   USE headers
   USE report
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: elev1, elev2
   INTEGER :: j, node1, node2
   !
   ! End of declarations
   !

   ! --- check nodes
   DO j = 1, NObjects(E_NODE)
      SELECT CASE (NOde(j)%datatype)
         ! --- dividers must have only 2 outlet links
      CASE (E_DIVIDER)
         IF (NOde(j)%degree > 2) CALL report_writeerrormsg(ERR_DIVIDER, NOde(j)%id)
         !break

         ! --- outfalls cannot have any outlet links
      CASE (E_OUTFALL)
         IF (NOde(j)%degree > 0) CALL report_writeerrormsg(ERR_OUTFALL, NOde(j)%id)
         !break

         ! --- storage nodes can have multiple outlets
      CASE (E_STORAGE)
         !break

         ! --- all other nodes allowed only one outlet link
      CASE DEFAULT
         IF (NOde(j)%degree > 1) CALL report_writeerrormsg(ERR_MULTI_OUTLET, NOde(j)%id)
      END SELECT
   END DO

   ! ---  check links
   DO j = 1, NObjects(LINK)
      node1 = ARrlink(j)%node1
      SELECT CASE (ARrlink(j)%datatype)
         ! --- non-dummy conduits cannot have adverse slope                  !(5.0.014 - LR)
      CASE (E_CONDUIT)
         node2 = ARrlink(j)%node2
         elev1 = ARrlink(j)%offset1 + NOde(node1)%invertelev
         elev2 = ARrlink(j)%offset2 + NOde(node2)%invertelev
         IF (elev1 < elev2 .AND. ARrlink(j)%xsect%datatype/=DUMMY) THEN
            CALL report_writeerrormsg(ERR_SLOPE, ARrlink(j)%id)
         END IF !(5.0.014 - LR)
         !break

         ! --- regulator links must be outlets of storage nodes
      CASE (E_ORIFICE)
      CASE (E_WEIR)
      CASE (E_OUTLET)
         IF (NOde(node1)%datatype/=E_STORAGE) CALL report_writeerrormsg(ERR_REGULATOR, &
               & ARrlink(j)%id)
      END SELECT
   END DO
END SUBROUTINE validatetreelayout


!=============================================================================
SUBROUTINE validategenerallayout()
   !
   !  Input:   none
   !  Output:  nonw
   !  Purpose: validates general conveyance system layout.
   !
   USE consts
   USE enums
   USE headers
   USE report
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, outletcount
   !
   ! End of declarations
   !
   outletcount = 0
   ! --- use node inflow attribute to count inflow connections
   DO i = 1, NObjects(E_NODE)
      NOde(i)%inflow = 0.0
   END DO

   ! --- examine each link
   DO j = 1, NObjects(LINK)
      ! --- update inflow link count of downstream node
      i = ARrlink(j)%node1
      IF (NOde(i)%datatype/=E_OUTFALL) i = ARrlink(j)%node2
      NOde(i)%inflow = NOde(i)%inflow + 1.0

      ! --- if link is dummy link or ideal pump then it must                !(5.0.010 - LR)
      !     be the only link exiting the upstream node
      ! !(5.0.010 - LR)
      ! !(5.0.010 - LR)
      IF ((ARrlink(j)%datatype == E_CONDUIT .AND. ARrlink(j)%xsect%datatype == DUMMY) .OR. &
            & (ARrlink(j)%datatype == E_PUMP .AND. PUmp(ARrlink(j)%subindex)%datatype == IDEAL_PUMP&
            )) &
            & THEN !(5.0.010 - LR)
         i = ARrlink(j)%node1
         IF (ARrlink(j)%direction < 0) i = ARrlink(j)%node2 !(5.0.014 - LR)
         IF (NOde(i)%degree > 1) CALL report_writeerrormsg(ERR_MULTI_DUMMY_LINK, NOde(i)%id)
         !(5.0.014 - LR)
      END IF
   END DO

   ! --- check each node to see if it qualifies as an outlet node
   !     (meaning that degree = 0)
   DO i = 1, NObjects(E_NODE)
      ! --- if node is of type Outfall, check that it has only 1
      !     connecting link (which can either be an outflow or inflow link)
      IF (NOde(i)%datatype == E_OUTFALL) THEN
         IF (NOde(i)%degree + int(NOde(i)%inflow) > 1) THEN
            CALL report_writeerrormsg(ERR_OUTFALL, NOde(i)%id)
         ELSE
            outletcount = outletcount + 1
         END IF
      END IF
   END DO
   IF (outletcount == 0) CALL report_writeerrormsg(ERR_NO_OUTLETS, "")

   ! --- reset node inflows back to zero
   DO i = 1, NObjects(E_NODE)
      IF (abs(NOde(i)%inflow - 0.0) < ZERO) NOde(i)%degree = -NOde(i)%degree !Node(i)%inflow = 0
      NOde(i)%inflow = 0.0
   END DO
END SUBROUTINE validategenerallayout


!=============================================================================

SUBROUTINE initnodedepths()
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: sets initial depth at nodes for Dyn. Wave flow routing.
   !
   USE consts
   USE enums
   USE headers
   USE modlink
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   INTEGER :: i, n
   REAL(KIND=REAL64) :: y
   !
   ! End of declarations
   !
   ! link or node index
   ! node index

   ! --- use Node().inflow as a temporary accumulator for depth in
   !     connecting links and Node().outflow as a temporary counter
   !     for the number of connecting links
   DO i = 1, NObjects(E_NODE) ! node water depth (ft)
      NOde(i)%inflow = 0.0
      NOde(i)%outflow = 0.0
   END DO

   ! --- total up flow depths in all connecting links into nodes
   DO i = 1, NObjects(LINK)
      IF (ARrlink(i)%newdepth > FUDGE) THEN
         y = ARrlink(i)%newdepth + ARrlink(i)%offset1
      ELSE
         y = 0.0
      END IF
      n = ARrlink(i)%node1
      NOde(n)%inflow = NOde(n)%inflow + y
      NOde(n)%outflow = NOde(n)%outflow + 1.0
      n = ARrlink(i)%node2
      NOde(n)%inflow = NOde(n)%inflow + y
      NOde(n)%outflow = NOde(n)%outflow + 1.0
   END DO

   ! --- if no user-supplied depth then set initial depth at non-storage/
   !     non-outfall nodes to average of depths in connecting links
   DO i = 1, NObjects(E_NODE)
      IF (NOde(i)%datatype == E_OUTFALL) CYCLE
      IF (NOde(i)%datatype == E_STORAGE) CYCLE
      IF (NOde(i)%initdepth > 0.0) CYCLE
      IF (NOde(i)%outflow > 0.0) NOde(i)%newdepth = NOde(i)%inflow / NOde(i)%outflow
   END DO

   ! --- compute initial depths at all outfall nodes
   DO i = 1, NObjects(LINK)
      CALL link_setoutfalldepth(i)
   END DO
END SUBROUTINE initnodedepths


!=============================================================================

SUBROUTINE initlinkdepths()
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: sets initial flow depths in conduits under Dyn. Wave routing.
   !
   USE consts
   USE enums
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Local variable declarations
   !
   INTEGER :: i
   REAL(KIND=REAL64) :: y, y1, y2
   !
   ! End of declarations
   !
   ! link index

   ! --- examine each link
   DO i = 1, NObjects(LINK) ! depths (ft)
      ! --- examine each conduit
      IF (ARrlink(i)%datatype == E_CONDUIT) THEN
         ! --- skip conduits with user-assigned initial flows
         !     (their depths have already been set to normal depth)
         !if ( arrLink(i)%q0 /= 0.0 ) cycle
         IF (abs(ARrlink(i)%q0) - 0 > tiny(1.0)) CYCLE

         ! --- set depth to average of depths at end nodes
         y1 = NOde(ARrlink(i)%node1)%newdepth - ARrlink(i)%offset1
         y1 = max(y1, 0.0_REAL64)
         y1 = min(y1, ARrlink(i)%xsect%yfull)
         y2 = NOde(ARrlink(i)%node2)%newdepth - ARrlink(i)%offset2
         y2 = max(y2, 0.0_REAL64)
         y2 = min(y2, ARrlink(i)%xsect%yfull)
         y = 0.5 * (y1 + y2)
         y = max(y, FUDGE)
         ARrlink(i)%newdepth = y
      END IF
   END DO
END SUBROUTINE initlinkdepths


!=============================================================================

SUBROUTINE initnodes()
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: sets initial inflow/outflow and volume for each node
   !
   USE consts
   USE enums
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   INTEGER :: i
   REAL(KIND=REAL64), EXTERNAL :: node_getvolume
   !
   ! End of declarations
   !

   DO i = 1, NObjects(E_NODE) !TODO: this is for .NET compile
      ! --- set default crown elevations here
      NOde(i)%crownelev = NOde(i)%invertelev
      !if ( Node(i).type == STORAGE )                                       !(5.0.012 - LR)
      !{                                                                    !(5.0.012 - LR)
      !    Node(i).crownElev += Node(i).fullDepth                          !(5.0.012 - LR)
      !}                                                                    !(5.0.012 - LR)

      ! --- initialize node inflow and outflow                              !(5.0.010 - LR)
      NOde(i)%inflow = NOde(i)%newlatflow
      NOde(i)%outflow = 0.0
      ! Node(i).newVolume = node_getVolume(i, Node(i).newDepth)            !(5.0.010 - LR)

      ! --- initialize node volume !(5.0.010 - LR)
      NOde(i)%newvolume = 0.0
      IF (ALlowponding .AND. NOde(i)%pondedarea > 0.0 .AND. NOde(i)%newdepth > NOde(i)%fulldepth) &
            & THEN
         NOde(i)%newvolume = NOde(i)%fullvolume + (NOde(i)%newdepth - NOde(i)%fulldepth) * NOde(i) &
               & %pondedarea
      ELSE
         NOde(i)%newvolume = node_getvolume(i, NOde(i)%newdepth)
      END IF
   END DO

   ! --- update nodal inflow/outflow at ends of each link
   !     (needed for Steady Flow & Kin. Wave routing)
   DO i = 1, NObjects(LINK)
      IF (ARrlink(i)%newflow >= 0.0) THEN
         NOde(ARrlink(i)%node1)%outflow = NOde(ARrlink(i)%node1)%outflow + ARrlink(i)%newflow
         NOde(ARrlink(i)%node2)%inflow = NOde(ARrlink(i)%node2)%inflow + ARrlink(i)%newflow
      ELSE
         NOde(ARrlink(i)%node1)%inflow = NOde(ARrlink(i)%node1)%inflow - ARrlink(i)%newflow
         NOde(ARrlink(i)%node2)%outflow = NOde(ARrlink(i)%node2)%outflow - ARrlink(i)%newflow
      END IF
   END DO
END SUBROUTINE initnodes


!=============================================================================

SUBROUTINE initlinks()
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   none
   !  Output:  none
   !  Purpose: sets initial upstream/downstream conditions in links.
   !
   !  Note: initNodes() must have been called first to properly
   !        initialize each node's crown elevation.
   !
   USE consts
   USE enums
   USE headers
   USE modxsect
   USE modlink
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, k
   REAL(KIND=REAL64) :: z
   !
   ! End of declarations
   !
   ! link index
   ! node index
   ! conduit or pump index

   ! --- examine each link
   DO i = 1, NObjects(LINK) ! crown elev. (ft)
      ! --- examine each conduit
      IF (ARrlink(i)%datatype == E_CONDUIT) THEN
         ! --- assign initial flow to both ends of conduit
         k = ARrlink(i)%subindex
         COnduit(k)%q1 = ARrlink(i)%newflow / COnduit(k)%barrels
         COnduit(k)%q2 = COnduit(k)%q1

         COnduit(k)%q1old = COnduit(k)%q1
         COnduit(k)%q2old = COnduit(k)%q2

         ! --- find areas based on initial flow depth
         !Conduit(k)%a1 = xsect_getAofY(&arrLink(i)%xsect, arrLink(i)%newDepth)
         COnduit(k)%a1 = xsect_getaofy(ARrlink(i)%xsect, ARrlink(i)%newdepth)
         COnduit(k)%a2 = COnduit(k)%a1
         !Conduit(k).aMid = Conduit(k).a1                                 !(5.0.013 - LR)

         ! --- compute initial volume from area
         ARrlink(i)%newvolume = COnduit(k)%a1 * link_getlength(i) * COnduit(k)%barrels
         ! !(5.0.015 - LR)
         ARrlink(i)%oldvolume = ARrlink(i)%newvolume
      END IF !(5.0.013 - LR)

      ! --- update crown elev. of nodes at either end
      j = ARrlink(i)%node1
      z = NOde(j)%invertelev + ARrlink(i)%offset1 + ARrlink(i)%xsect%yfull
      NOde(j)%crownelev = max(NOde(j)%crownelev, z)
      j = ARrlink(i)%node2
      z = NOde(j)%invertelev + ARrlink(i)%offset2 + ARrlink(i)%xsect%yfull
      NOde(j)%crownelev = max(NOde(j)%crownelev, z)
      !}                                                                    !(5.0.013 - LR)
   END DO
END SUBROUTINE initlinks


!=============================================================================

FUNCTION getlinkinflow(J, Dt)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j  = link index
   !           dt = routing time step (sec)
   !  Output:  returns link inflow (cfs)
   !  Purpose: finds flow into upstream end of link at current time step under
   !           Steady or Kin. Wave routing.
   !
   USE headers
   USE modlink
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL(KIND=REAL64) :: getlinkinflow
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: Dt
   !
   ! Local variable declarations
   !
   INTEGER :: n1
   REAL(KIND=REAL64), EXTERNAL :: node_getmaxoutflow
   REAL(KIND=REAL64) :: q
   !
   ! End of declarations
   !
   n1 = ARrlink(J)%node1

   IF (ARrlink(J)%datatype == E_CONDUIT .OR. ARrlink(J)%datatype == E_PUMP .OR. NOde(n1) &
         & %datatype == E_STORAGE) THEN
      q = link_getinflow(J)
   ELSE
      q = 0.0
   END IF
   getlinkinflow = node_getmaxoutflow(n1, q, Dt)
END FUNCTION getlinkinflow


!!
!!=============================================================================
!
!subroutine updateStorageState(int i, int j, int links[], double dt)
!!
!!  Input:   i = index of storage node
!!           j = current position in links array
!!           links = array of topo-sorted link indexes
!!           dt = routing time step (sec)
!!  Output:  none
!!  Purpose: updates depth and volume of a storage node using successive
!!           approximation with under-relaxation for Steady or Kin. Wave
!!           routing.
!!
!    int    iter;                       ! iteration counter
!    int    stopped;                    ! TRUE when iterations stop
!    double vFixed;                     ! fixed terms of flow balance eqn.
!    double v2;                         ! new volume estimate (ft3)
!    double d1;                         ! initial value of storage depth (ft)
!    double d2;                         ! updated value of storage depth (ft)
!    double outflow;                    ! outflow rate from storage (cfs)
!
!    ! --- see if storage node needs updating
!    if ( Node[i].type != STORAGE ) return;
!    if ( Node[i].updated ) return;
!
!    ! --- compute terms of flow balance eqn.
!    !       v2 = v1 + (inflow - outflow)*dt
!    !     that do not depend on storage depth at end of time step
!    vFixed = Node[i].oldVolume +
!             0.5 * (Node[i].oldNetInflow + Node[i].inflow) * dt;
!    d1 = Node[i].newDepth;
!
!    ! --- iterate finding outflow (which depends on depth) and subsequent
!    !     new volume and depth until negligible depth change occurs
!    iter = 1;
!    stopped = FALSE;
!    while ( iter < MAXITER && !stopped )
!    {
!        ! --- find total flow in all outflow links
!        outflow = getStorageOutflow(i, j, links, dt);
!
!        ! --- find new volume from flow balance eqn.
!        v2 = vFixed - 0.5 * outflow * dt - node_getLosses(i, dt);              !(5.0.019 - LR)
!
!!!  The code below was modified to consider ponding.  !!                   !(5.0.012 - LR)
!
!        ! --- limit volume to full volume if no ponding
!        !     and compute overflow rate
!        v2 = MAX(0.0, v2);
!        Node[i].overflow = 0.0;
!        if ( v2 > Node[i].fullVolume )
!        {
!            Node[i].overflow = (v2 - MAX(Node[i].oldVolume,
!                                         Node[i].fullVolume)) / dt;
!            if ( !AllowPonding || Node[i].pondedArea == 0.0 )
!                v2 = Node[i].fullVolume;
!        }
!
!        ! --- update node's volume & depth
!        Node[i].newVolume = v2;
!        if ( v2 > Node[i].fullVolume ) d2 = node_getPondedDepth(i, v2);
!        else d2 = node_getDepth(i, v2);
!        Node[i].newDepth = d2;
!
!!!  End of updated code.  !!                                               !(5.0.012 - LR)
!
!        ! --- use under-relaxation to estimate new depth value
!        !     and stop if close enough to previous value
!        d2 = (1.0 - OMEGA)*d1 + OMEGA*d2;
!        if ( abs(d2 - d1) <= STOPTOL ) stopped = TRUE;
!
!        ! --- update old depth with new value and continue to iterate
!        Node[i].newDepth = d2;
!        d1 = d2;
!        iter++;
!    }
!
!    ! --- mark node as being updated
!    Node[i].updated = TRUE;
!end subroutine updateStorageState
!
!!=============================================================================

FUNCTION getstorageoutflow(I, J, Links, Dt)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   i = index of storage node
   !           j = current position in links array
   !           links = array of topo-sorted link indexes
   !           dt = routing time step (sec)
   !  Output:  returns total outflow from storage node (cfs)
   !  Purpose: computes total flow released from a storage node.
   !
   USE consts
   USE enums
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: getstorageoutflow
   INTEGER, INTENT(IN) :: I
   INTEGER, INTENT(IN) :: J
   INTEGER, INTENT(IN), DIMENSION(:) :: Links
   REAL(KIND=REAL64), INTENT(IN) :: Dt
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64), EXTERNAL :: getlinkinflow
   INTEGER :: k, m
   REAL(KIND=REAL64) :: outflow
   !
   ! End of declarations
   !

   outflow = 0.0

   Loop_1_1: DO k = J, NObjects(LINK)
      m = Links(k)
      IF (ARrlink(m)%node1/=I) EXIT Loop_1_1
      outflow = outflow + getlinkinflow(m, Dt)
   END DO Loop_1_1
   getstorageoutflow = REAL(outflow, KIND=KIND(getstorageoutflow))
END FUNCTION getstorageoutflow


!
!!=============================================================================
!!subroutine setNewNodeState(int j, double dt)
!!!
!!!  Input:   j  = node index
!!!           dt = time step (sec)
!!!  Output:  none
!!!  Purpose: updates state of node after current time step
!!!           for Steady Flow or Kinematic Wave flow routing.
!!!
!!{
!!    int   canPond;                     ! TRUE if ponding can occur at node
!!    double newNetInflow;               ! inflow - outflow at node (cfs)
!!
!!    ! --- storage nodes have already been updated                             !(5.0.021 - LR)
!!    if ( Node[j].type == STORAGE ) return;                                     !(5.0.021 - LR)
!!
!!    ! --- update stored volume using mid-point integration
!!    newNetInflow = Node[j].inflow - Node[j].outflow;
!!    Node[j].newVolume = Node[j].oldVolume +
!!                        0.5 * (Node[j].oldNetInflow + newNetInflow) * dt;
!!    if ( Node[j].newVolume < FUDGE ) Node[j].newVolume = 0.0;                  !(5.0.010 - LR)
!!
!!    ! --- determine any overflow lost from system
!!    Node[j].overflow = 0.0;
!!    canPond = (AllowPonding && Node[j].pondedArea > 0.0);
!!
!!!!  The following code was updated to consider all overflow  !!            !(5.0.012 - LR)
!!!!  as flooding whether or not ponding occurs.               !!
!!    if ( Node[j].newVolume > Node[j].fullVolume )
!!    {
!!        Node[j].overflow = (Node[j].newVolume - MAX(Node[j].oldVolume,
!!                            Node[j].fullVolume)) / dt;
!!        if ( Node[j].overflow < FUDGE ) Node[j].overflow = 0.0;
!!        if ( !canPond ) Node[j].newVolume = Node[j].fullVolume;
!!    }
!!!!  End of update.  !!                                                     !(5.0.012 - LR)
!!
!!    ! --- compute a depth from volume
!!    !     (depths at upstream nodes are subsequently adjusted in
!!    !     setNewLinkState to reflect depths in connected conduit)
!!    Node[j].newDepth = node_getDepth(j, Node[j].newVolume);                    !(5.0.019 - LR)
!!end subroutine setNewNodeState
!
!!=============================================================================
!!subroutine setNewLinkState(int j)
!!!
!!!  Input:   j = link index
!!!  Output:  none
!!!  Purpose: updates state of link after current time step under
!!!           Steady Flow or Kinematic Wave flow routing
!!!
!!    int   k;
!!    double a, y1, y2;                                                          !(5.0.013 - LR)
!!
!!    Link[j].newDepth = 0.0;
!!    Link[j].newVolume = 0.0;
!!
!!    if ( Link[j].type == CONDUIT )
!!    {
!!        ! --- find avg. depth from entry/exit conditions
!!        k = Link[j].subIndex;
!!        a = 0.5 * (Conduit[k].a1 + Conduit[k].a2);                             !(5.0.013 - LR)
!!        Link[j].newVolume = a * link_getLength(j) * Conduit[k].barrels;        !(5.0.015 - LR)
!!        y1 = xsect_getYofA(&Link[j].xsect, Conduit[k].a1);
!!        y2 = xsect_getYofA(&Link[j].xsect, Conduit[k].a2);
!!        Link[j].newDepth = 0.5 * (y1 + y2);
!!
!!        ! --- update depths at end nodes
!!        updateNodeDepth(Link[j].node1, y1 + Link[j].offset1);
!!        updateNodeDepth(Link[j].node2, y2 + Link[j].offset2);
!!
!!        ! --- check if capacity limited                                       !(5.0.012 - LR)
!!        if ( Conduit[k].a1 >= Link[j].xsect.aFull )                            !(5.0.012 - LR)
!!             Conduit[k].capacityLimited = TRUE;                                !(5.0.012 - LR)
!!        else Conduit[k].capacityLimited = FALSE;                               !(5.0.012 - LR)
!!    }
!!end subroutine setNewLinkState
!
!!=============================================================================

SUBROUTINE updatenodedepth(I, Y)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   i = node index
   !           y = flow depth (ft)
   !  Output:  none
   !  Purpose: updates water depth at a node with a possibly higher value.
   !
   USE consts
   USE enums
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: I
   REAL(KIND=REAL64), INTENT(IN) :: Y
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: ym
   !
   ! End of declarations
   !

   ym = Y

   ! --- storage nodes were updated elsewhere
   IF (NOde(I)%datatype == E_STORAGE) RETURN

   ! --- if non-outfall node is flooded, then use full depth                 !(5.0.010 - LR)
   ! !(5.0.010 - LR)
   IF (NOde(I)%datatype/=E_OUTFALL .AND. NOde(I)%overflow > 0.0) ym = NOde(I)%fulldepth
   !(5.0.010 - LR)

   ! --- if current new depth below y
   IF (NOde(I)%newdepth < ym) THEN
      ! --- update new depth
      NOde(I)%newdepth = ym

      ! --- depth cannot exceed full depth (if value exists)
      IF (NOde(I)%fulldepth > 0.0 .AND. ym > NOde(I)%fulldepth) NOde(I)%newdepth = NOde(I)%fulldepth
   END IF
END SUBROUTINE updatenodedepth


!=============================================================================

FUNCTION steadyflow_execute(J, Qin, Qout)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = link index
   !           qin = inflow to link (cfs)
   !  Output:  qin = adjusted inflow to link (limited by flow capacity) (cfs)
   !           qout = link's outflow (cfs)
   !           returns 1 if successful
   !  Purpose: performs steady flow routing through a single link.
   !
   USE consts
   USE enums
   USE headers
   USE modxsect
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: steadyflow_execute
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(INOUT) :: Qin
   REAL(KIND=REAL64), INTENT(INOUT) :: Qout
   !
   ! Local variable declarations
   !
   INTEGER :: k
   REAL(KIND=REAL64) :: q, s
   !
   ! End of declarations
   !

   ! --- use Manning eqn. to compute flow area for conduits
   IF (ARrlink(J)%datatype == E_CONDUIT) THEN
      k = ARrlink(J)%subindex
      q = Qin / COnduit(k)%barrels
      IF (ARrlink(J)%xsect%datatype == DUMMY) THEN
         COnduit(k)%a1 = 0.0 !(5.0.013 - LR)
      ELSE IF (q > ARrlink(J)%qfull) THEN !(5.0.012 - LR)
         q = ARrlink(J)%qfull !(5.0.012 - LR)
         COnduit(k)%a1 = ARrlink(J)%xsect%afull !(5.0.013 - LR)
         Qin = q * COnduit(k)%barrels
      ELSE
         s = q / COnduit(k)%beta
         !TODO: need to use pointer here??
         !Conduit(k)%a1 = xsect_getAofS(&arrLink(j)%xsect, s)              !(5.0.013 - LR)
         COnduit(k)%a1 = xsect_getaofs(ARrlink(J)%xsect, s)
      END IF
      !Conduit(k).a1 = Conduit(k).aMid                                     !(5.0.013 - LR)
      COnduit(k)%a2 = COnduit(k)%a1
      COnduit(k)%q1 = q
      COnduit(k)%q2 = q
      Qout = q * COnduit(k)%barrels
   ELSE
      Qout = Qin
   END IF
   steadyflow_execute = 1
END FUNCTION steadyflow_execute
