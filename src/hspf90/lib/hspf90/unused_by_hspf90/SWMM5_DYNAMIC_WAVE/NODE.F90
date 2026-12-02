!-----------------------------------------------------------------------------
!   node.c
!
!   Project:  EPA SWMM5
!   Version:  5.0
!   Date:     6/19/07   (Build 5.0.010)
!             2/4/08    (Build 5.0.012)
!             1/21/09   (Build 5.0.014)
!             4/10/09   (Build 5.0.015)
!             6/22/09   (Build 5.0.016)
!             11/18/09  (Build 5.0.018)
!             07/30/10  (Build 5.0.019)
!   Author:   L. Rossman
!
!   Conveyance system node functions.
!-----------------------------------------------------------------------------

!#include <malloc.h>
!#include <string.h>
!#include <math.h>
!#include "headers.h"
!#include "findroot.h"
!
!
!-----------------------------------------------------------------------------
!  External functions (declared in funcs.h)
!-----------------------------------------------------------------------------
!  node_readParams        (called from readNode in input.c)
!  node_validate          (called from project_validate)
!  node_initState         (called from project_init)
!  node_setOldHydState    (called from routing_execute)
!  node_setOldQualState   (called from routing_execute)
!  node_initInflow        (called from routing_execute)
!  node_setOutletDepth    (called from routing_execute)
!  node_getLosses         (called from removeLosses in routing.c)             !(5.0.015 - LR)
!  node_getSystemOutflow  (called from removeOutflows in routing.c)
!  node_getResults        (called from output_saveNodeResults)
!  node_getSurfArea
!  node_getDepth
!  node_getVolume
!  node_getPondedDepth
!  node_getPondedArea
!  node_getOutflow
!  node_getMaxOutflow

!!-----------------------------------------------------------------------------
!!  Local functions
!!-----------------------------------------------------------------------------
!static void   node_setParams(int j, int type, int k, double x())
!static int    junc_readParams(int j, int k, char* tok(), int ntoks)
!
!static int    outfall_readParams(int j, int k, char* tok(), int ntoks)
!static void   outfall_setOutletDepth(int j, double yNorm, double yCrit, double z)
!
!static int    storage_readParams(int j, int k, char* tok(), int ntoks)
!static int    storage_readInfilParams(int j, char* tok(), int ntoks, int n)   !(5.0.015 - LR)
!static double storage_getDepth(int j, double v)
!static double storage_getVolume(int j, double d)
!static double storage_getSurfArea(int j, double d)
!static void   storage_getVolDiff(double y, double* f, double* df)
!static double storage_getOutflow(int j, int i)
!static double storage_getLosses(int j, double tStep)                          !(5.0.019 - LR)
!
!static int    divider_readParams(int j, int k, char* tok(), int ntoks)
!static void   divider_validate(int j)
!static double divider_getOutflow(int j, int link)

!!=============================================================================
!
!int node_readParams(int j, int type, int k, char* tok(), int ntoks)
!!
!!  Input:   j = node index
!!           type = node type code
!!           k = index of node type
!!           tok() = array of string tokens
!!           ntoks = number of tokens
!!  Output:  returns an error code
!!  Purpose: reads node properties from a tokenized line of input.
!!
!{
!    switch ( type )
!    {
!      case JUNCTION: return junc_readParams(j, k, tok, ntoks)
!      case OUTFALL:  return outfall_readParams(j, k, tok, ntoks)
!      case STORAGE:  return storage_readParams(j, k, tok, ntoks)
!      case DIVIDER:  return divider_readParams(j, k, tok, ntoks)
!      default:       return 0
!    }
!}
!
!=============================================================================

SUBROUTINE node_setparams(J, Nodetype, K, X, Qi)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           nodetype = node type code
   !           k = index of node type
   !           x() = array of property values
   !  Output:  none
   !  Purpose: assigns property values to a node.
   !
   USE consts
   USE enums
   USE headers
   USE swmm5futil
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: J
   INTEGER, INTENT(IN) :: Nodetype
   INTEGER, INTENT(IN) :: K
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(11) :: X
   REAL(KIND=REAL64), INTENT(IN) :: Qi
   !
   ! End of declarations
   !

   NOde(J)%datatype = INT(Nodetype, KIND=KIND(NOde(J)%datatype))
   NOde(J)%subindex = INT(K, KIND=KIND(NOde(J)%subindex))
   NOde(J)%invertelev = X(1) / ucf(LENGTH)
   !write(24,*) 'node set invert ',j,Node(j)%invertElev,x(1),UCF(LENGTH)
   NOde(J)%crownelev = NOde(J)%invertelev
   NOde(J)%initdepth = 0.0
   NOde(J)%newvolume = 0.0
   NOde(J)%fullvolume = 0.0
   NOde(J)%fulldepth = 0.0
   NOde(J)%surdepth = 0.0
   NOde(J)%pondedarea = 0.0
   NOde(J)%degree = 0
   NOde(J)%qualinit = Qi
   SELECT CASE (Nodetype)
   CASE (JUNCTION)
      NOde(J)%fulldepth = X(2) / ucf(LENGTH)
      NOde(J)%initdepth = X(3) / ucf(LENGTH)
      NOde(J)%surdepth = X(4) / ucf(LENGTH)
      NOde(J)%pondedarea = X(5) / (ucf(LENGTH) * ucf(LENGTH))
      !break

   CASE (E_OUTFALL)
      OUtfall(K)%datatype = INT(int(X(2)), KIND=KIND(OUtfall(K)%datatype))
      OUtfall(K)%fixedstage = X(3) / ucf(LENGTH)
      OUtfall(K)%tidecurve = INT(int(X(4)), KIND=KIND(OUtfall(K)%tidecurve))
      OUtfall(K)%stageseries = INT(int(X(5)), KIND=KIND(OUtfall(K)%stageseries))
      IF (X(6) == 1) THEN
         OUtfall(K)%hasflapgate = .TRUE. !ichar(x(6))
      ELSE IF (X(6) == 0) THEN
         OUtfall(K)%hasflapgate = .FALSE. !ichar(x(6))
      END IF
      !break

   CASE (E_STORAGE)
      NOde(J)%fulldepth = X(2) / ucf(LENGTH)
      NOde(J)%initdepth = X(3) / ucf(LENGTH)
      STorage(K)%acoeff = X(4)
      STorage(K)%aexpon = X(5)
      STorage(K)%aconst = X(6)
      STorage(K)%acurve = INT(int(X(7)), KIND=KIND(STorage(K)%acurve))
      NOde(J)%pondedarea = X(8) / (ucf(LENGTH) * ucf(LENGTH))
      STorage(K)%fevap = X(9)
      !break

   CASE (E_DIVIDER)
      DIvider(K)%LINK = INT(int(X(2)), KIND=KIND(DIvider(K)%LINK))
      DIvider(K)%datatype = INT(int(X(3)), KIND=KIND(DIvider(K)%datatype))
      DIvider(K)%flowcurve = INT(int(X(4)), KIND=KIND(DIvider(K)%flowcurve))
      DIvider(K)%qmin = X(5) / ucf(FLOW)
      DIvider(K)%dhmax = X(6)
      DIvider(K)%cweir = X(7)
      NOde(J)%fulldepth = X(8) / ucf(LENGTH)
      NOde(J)%initdepth = X(9) / ucf(LENGTH)
      NOde(J)%surdepth = X(10) / ucf(LENGTH)
      NOde(J)%pondedarea = X(11) / (ucf(LENGTH) * ucf(LENGTH))
      !break
   END SELECT
END SUBROUTINE node_setparams


!
!=============================================================================

SUBROUTINE node_validate(J)
   !
   !  Input:   j = node index
   !  Output:  none
   !  Purpose: validates a node's properties.
   !

   USE headers
   USE report
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: J
   !
   ! End of declarations
   !
   ! --- see if full depth was increased to accommodate conduit crown        !(5.0.014 - LR)
   !(5.0.014 - LR)
   !(5.0.015 - LR)
   IF (NOde(J)%fulldepth > NOde(J)%olddepth .AND. NOde(J)%olddepth > 0.0) THEN
      CALL report_writewarningmsg(WARN02, NOde(J)%id)
   END IF
   !(5.0.014 - LR)

   ! --- check that initial depth does not exceed max. depth
   IF (NOde(J)%initdepth > NOde(J)%fulldepth + NOde(J)%surdepth) THEN
      CALL report_writeerrormsg(ERR_NODE_DEPTH, NOde(J)%id)
   END IF

   !if ( Node(j)%datatype == E_DIVIDER ) call divider_validate(j)
END SUBROUTINE node_validate


!

!=============================================================================

SUBROUTINE node_initinflow(J, Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           tStep = time step (sec)
   !  Output:  none
   !  Purpose: initializes a node's inflow at start of next time step.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: Tstep
   !
   ! End of declarations
   !
   ! --- initialize inflow & outflow
   NOde(J)%oldflowinflow = NOde(J)%inflow
   !write(24,*) 'INIT NODE INFLOW ',j,Node(j)%inflow
   NOde(J)%oldnetinflow = NOde(J)%inflow - NOde(J)%outflow
   NOde(J)%inflow = NOde(J)%newlatflow
   NOde(J)%outflow = 0.0

   ! --- set overflow to any excess stored volume
   IF (NOde(J)%newvolume > NOde(J)%fullvolume) THEN
      NOde(J)%overflow = (NOde(J)%newvolume - NOde(J)%fullvolume) / Tstep
   ELSE
      NOde(J)%overflow = 0.0
   END IF
END SUBROUTINE node_initinflow


!=============================================================================

SUBROUTINE node_initstate(J)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !  Output:  none
   !  Purpose: initializes a node's state variables at start of simulation.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: J
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64), EXTERNAL :: node_getvolume
   INTEGER :: p
   !
   ! End of declarations
   !

   ! --- initialize depth
   NOde(J)%olddepth = NOde(J)%initdepth
   !TODO: this is for .NET compile
   NOde(J)%newdepth = NOde(J)%olddepth
   NOde(J)%crownelev = NOde(J)%invertelev

   ! --- initialize volume
   !  Node(j).fullVolume = 0.0                                                  !(5.0.014 - LR)
   !  Node(j).newVolume = 0.0                                                   !(5.0.014 - LR)
   NOde(J)%fullvolume = node_getvolume(J, NOde(J)%fulldepth)
   NOde(J)%oldvolume = node_getvolume(J, NOde(J)%olddepth)
   NOde(J)%newvolume = NOde(J)%oldvolume

   ! --- initialize water quality state
   DO p = 1, NObjects(E_POLLUT)
      NOde(J)%oldqual(p) = NOde(J)%qualinit
      NOde(J)%newqual(p) = NOde(J)%qualinit
   END DO

   ! --- initialize any inflow
   NOde(J)%oldlatflow = 0.0
   NOde(J)%newlatflow = 0.0

   ! --- initialize HRT in storage nodes
   !call grnampt_initState(Storage(Node(j)%subIndex)%infil)                    !(5.0.015 - LR)
   IF (NOde(J)%datatype == E_STORAGE) STorage(NOde(J)%subindex)%hrt = 0.0
END SUBROUTINE node_initstate


!
!!=============================================================================
!
!void node_setOldHydState(int j)
!!
!!  Input:   j = node index
!!  Output:  none
!!  Purpose: replaces a node's old hydraulic state values with new ones.
!!
!{
!    Node(j).oldDepth    = Node(j).newDepth
!    Node(j).oldLatFlow  = Node(j).newLatFlow
!    Node(j).oldVolume   = Node(j).newVolume
!}
!
!!=============================================================================
!
SUBROUTINE node_setoldqualstate(J)
   !
   !  Input:   j = node index
   !  Output:  none
   !  Purpose: replaces a node's old water quality state values with new ones.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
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
      NOde(J)%oldqual(p) = NOde(J)%newqual(p)
      NOde(J)%newqual(p) = 0.0
   END DO
END SUBROUTINE node_setoldqualstate


!
!!=============================================================================
!
!double node_getDepth(int j, double v)
!!
!!  Input:   j = node index
!!           v = volume (ft3)
!!  Output:  returns depth of water at a node (ft)
!!  Purpose: computes a node's water depth from its volume.
!!
!{
!    switch ( Node(j)%datatype )
!    {
!      case STORAGE: return storage_getDepth(j, v)
!      default:      return 0.0
!    }
!}
!
!=============================================================================

FUNCTION node_getvolume(J, D)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           d = water depth (ft)
   !  Output:  returns volume of water at a node (ft3)
   !  Purpose: computes volume stored at a node from its water depth.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Function and Dummy argument declarations
   !
   REAL(KIND=REAL64) :: node_getvolume
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: D
   !
   ! End of declarations
   !
   !real(kind=dp) :: storage_getVolume
   SELECT CASE (NOde(J)%datatype)
   CASE (E_STORAGE)
      !node_getVolume = storage_getVolume(j, d)
      RETURN
   CASE DEFAULT
      IF (NOde(J)%fulldepth > 0.0) THEN !(5.0.014 - LR)
         node_getvolume = NOde(J)%fullvolume * (D / NOde(J)%fulldepth) !(5.0.014 - LR)
      ELSE
         node_getvolume = 0.0
      END IF
      RETURN
   END SELECT
END FUNCTION node_getvolume


!
!=============================================================================

FUNCTION node_getsurfarea(J, D)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           d = water depth (ft)
   !  Output:  returns surface area of water at a node (ft2)
   !  Purpose: computes surface area of water stored at a node from water depth.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Function and Dummy argument declarations
   !
   REAL(KIND=REAL64) :: node_getsurfarea
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: D
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64), EXTERNAL :: storage_getsurfarea
   !
   ! End of declarations
   !
   SELECT CASE (NOde(J)%datatype)
   CASE (E_STORAGE)
      node_getsurfarea = storage_getsurfarea(J, D)
   CASE DEFAULT
      node_getsurfarea = 0.0
   END SELECT
END FUNCTION node_getsurfarea


!=============================================================================

FUNCTION node_getoutflow(J, K)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT16, &
         REAL64
   !
   !  Input:   j = node index
   !           k = link index
   !  Output:  returns flow rate (cfs)
   !  Purpose: computes outflow from node available for inflow into a link.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Function and Dummy argument declarations
   !
   REAL :: node_getoutflow
   INTEGER(KIND=INT16), INTENT(IN) :: J
   INTEGER, INTENT(IN) :: K
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: lval
   !
   ! End of declarations
   !

   SELECT CASE (NOde(J)%datatype) !kind= 2
   CASE (E_DIVIDER)
      !lVal = divider_getOutflow(j, k)
   CASE (E_STORAGE)
      !lVal = storage_getOutflow(j, k)
   CASE DEFAULT
      lval = NOde(J)%inflow + NOde(J)%overflow
   END SELECT
   node_getoutflow = REAL(lval, KIND=KIND(node_getoutflow))
END FUNCTION node_getoutflow


!
!=============================================================================

FUNCTION node_getmaxoutflow(J, Q, Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           q = original outflow rate (cfs)
   !           tStep = time step (sec)
   !  Output:  returns modified flow rate (cfs)
   !  Purpose: limits outflow rate from a node with storage volume.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Function and Dummy argument declarations
   !
   REAL :: node_getmaxoutflow
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: Q
   REAL(KIND=REAL64), INTENT(IN) :: Tstep
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: mq, qmax
   !
   ! End of declarations
   !
   mq = Q
   IF (NOde(J)%fullvolume > 0.0) THEN
      qmax = NOde(J)%inflow + NOde(J)%oldvolume / Tstep !(5.0.014 - LR)
      IF (mq > qmax) mq = qmax
   END IF
   node_getmaxoutflow = REAL(max(0.0_REAL64, mq), KIND=KIND(node_getmaxoutflow))
END FUNCTION node_getmaxoutflow


!
!=============================================================================

FUNCTION node_getsystemoutflow(J, Isflooded)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           isFlooded = TRUE if node becomes flooded
   !  Output:  returns flow rate lost from system (cfs)
   !  Purpose: computes flow rate at outfalls and flooded nodes.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Function and Dummy argument declarations
   !
   REAL :: node_getsystemoutflow
   INTEGER, INTENT(IN) :: J
   INTEGER, INTENT(INOUT) :: Isflooded
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: outflow
   !
   ! End of declarations
   !

   outflow = 0.0

   ! --- assume there is no flooding
   Isflooded = 0 !FALSE

   ! --- if node is an outfall
   IF (NOde(J)%datatype == E_OUTFALL) THEN
      ! --- node receives inflow from outfall conduit
      IF (NOde(J)%outflow == 0.0) THEN
         outflow = NOde(J)%inflow
         ! --- node sends flow into outfall conduit
         !     (therefore it has a negative outflow)
      ELSE
         outflow = -1.0 * NOde(J)%outflow
         NOde(J)%inflow = abs(outflow) !(5.0.015 - LR)
      END IF !(5.0.015 - LR)
      ! --- set overflow and volume to 0
      NOde(J)%overflow = 0.0
      NOde(J)%newvolume = 0.0
      ! --- node is a terminal node under Steady or Kin. Wave routing
   ELSE IF (ROutemodel/=DW .AND. NOde(J)%degree == 0 .AND. NOde(J)%datatype/=E_STORAGE) THEN
      IF (NOde(J)%outflow == 0.0) outflow = NOde(J)%inflow
      NOde(J)%overflow = 0.0
      NOde(J)%newvolume = 0.0
      ! --- otherwise node is an interior node and any
      !     overflow is considered as system outflow and flooding
   ELSE
      IF (NOde(J)%newvolume <= NOde(J)%fullvolume) outflow = NOde(J)%overflow
      !(5.0.012 - LR)
      IF (outflow > 0.0) Isflooded = 1 !TRUE
   END IF
   node_getsystemoutflow = REAL(outflow, KIND=KIND(node_getsystemoutflow))
END FUNCTION node_getsystemoutflow


!
!=============================================================================

SUBROUTINE node_getresults(J, F) !, x)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index, int
   !           f = weighting factor, double
   !           x() = array of nodal reporting variables, float
   !  Output:  none
   !  Purpose: computes weighted average of old and new results at a node.
   !
   USE headers
   USE swmm5futil
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: F
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: f1, z
   INTEGER :: p
   !
   ! End of declarations
   !

   !real(kind=dp), dimension(1:), intent(inout) :: x
   f1 = 1.0 - F

   z = (f1 * NOde(J)%olddepth + F * NOde(J)%newdepth) * ucf(LENGTH)
   NOderesults(NODE_DEPTH) = z * 1.0D00 !(float)z
   z = NOde(J)%invertelev * ucf(LENGTH)
   NOderesults(NODE_HEAD) = NOderesults(NODE_DEPTH) + z * 1.0D00 !(float)z
   z = (f1 * NOde(J)%oldvolume + F * NOde(J)%newvolume) * ucf(VOLUME)
   NOderesults(NODE_VOLUME) = z * 1.0D00 !(float)z
   z = (f1 * NOde(J)%oldlatflow + F * NOde(J)%newlatflow) * ucf(FLOW)
   NOderesults(NODE_LATFLOW) = z * 1.0D00 !(float)z
   z = (f1 * NOde(J)%oldflowinflow + F * NOde(J)%inflow) * ucf(FLOW)
   !write(24,*) 'NODE RESULTS ',j,z,Node(j)%oldFlowInflow,Node(j)%inflow
   NOderesults(NODE_INFLOW) = z * 1.0D00 !(float)z
   z = NOde(J)%overflow * ucf(FLOW)
   NOderesults(NODE_OVERFLOW) = z * 1.0D00 !(float)z
   DO p = 1, NObjects(E_POLLUT)
      z = f1 * NOde(J)%oldqual(p) + F * NOde(J)%newqual(p)
      NOderesults(NODE_QUAL + p - 1) = z * 1.0D00 !(float)z
   END DO
END SUBROUTINE node_getresults


!

!=============================================================================

SUBROUTINE node_setoldhydstate(J)
   !
   !  Input:   j = node index
   !  Output:  none
   !  Purpose: replaces a node's old hydraulic state values with new ones.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: J
   !
   ! End of declarations
   !
   NOde(J)%olddepth = NOde(J)%newdepth
   NOde(J)%oldlatflow = NOde(J)%newlatflow
   NOde(J)%oldvolume = NOde(J)%newvolume
END SUBROUTINE node_setoldhydstate


!!=============================================================================
!
SUBROUTINE node_setoutletdepth(J, Ynorm, Ycrit, Z)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           yNorm = normal flow depth (ft)
   !           yCrit = critical flow depth (ft)
   !           z = offset of connecting outfall link from node invert (ft)
   !  Output:  none
   !  Purpose: sets water depth at a node that serves as an outlet point.
   !

   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: Ynorm
   REAL(KIND=REAL64), INTENT(IN) :: Ycrit
   REAL(KIND=REAL64), INTENT(IN) :: Z
   EXTERNAL outfall_setoutletdepth
   !
   ! End of declarations
   !

   SELECT CASE (NOde(J)%datatype)
      ! --- do nothing if outlet is a storage unit
   CASE (E_STORAGE)
      RETURN

      ! --- if outlet is a designated outfall then use outfall's specs
   CASE (E_OUTFALL)
      CALL outfall_setoutletdepth(J, Ynorm, Ycrit, Z)
      !break

      ! --- for all other nodes, use min. of critical & normal depths
   CASE DEFAULT
      IF (Z > 0.0) THEN
         NOde(J)%newdepth = 0.0
      ELSE
         NOde(J)%newdepth = min(Ynorm, Ycrit)
      END IF
   END SELECT
END SUBROUTINE node_setoutletdepth


!
!!=============================================================================
!
!double node_getPondedDepth(int j, double v)
!!
!!  Input:   j = node index
!!           v = water volume (ft3)
!!  Output:  returns depth of water at a node (ft)
!!  Purpose: computes depth of water at a node based on volume.
!!
!{
!    double y
!
!    ! --- if volume below full volume, use normal getDepth function
!    if ( v <= Node(j).fullVolume ) return node_getDepth(j, v)
!
!    ! --- find ponded volume
!    v = v - Node(j).fullVolume
!
!    ! --- depth equals full depth + ponded volume / ponded area
!    y = Node(j).fullDepth
!    if ( Node(j).pondedArea > 0.0 ) y += v / Node(j).pondedArea
!    return y
!}
!
!=============================================================================

FUNCTION node_getpondedarea(J, D)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           d = water depth (ft)
   !  Output:  returns surface area of water at a node (ft2)
   !  Purpose: computes surface area of water at a node based on depth.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Function and Dummy argument declarations
   !
   REAL :: node_getpondedarea
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: D
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: a, ld
   REAL(KIND=REAL64), EXTERNAL :: node_getsurfarea
   !
   ! End of declarations
   !

   ld = D

   ! --- use regular getSurfArea function if node not flooded
   IF (ld <= NOde(J)%fulldepth .OR. NOde(J)%pondedarea == 0.0) THEN
      node_getpondedarea = REAL(node_getsurfarea(J, ld), KIND=KIND(node_getpondedarea))
      RETURN
   END IF

   ! --- compute ponded depth
   ld = ld - NOde(J)%fulldepth

   ! --- use ponded area for flooded node                                    !(5.0.019 - LR)
   a = NOde(J)%pondedarea !(5.0.019 - LR)
   IF (a <= 0.0) a = node_getsurfarea(J, NOde(J)%fulldepth)
   node_getpondedarea = REAL(a, KIND=KIND(node_getpondedarea))
END FUNCTION node_getpondedarea


!
!=============================================================================

FUNCTION node_getlosses(J, Tstep) !(5.0.019 - LR)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           evap = system evaporation rate (ft/sec)
   !  Output:  returns evaporation rate at node (ft3)
   !  Purpose: computes node's volume lost to evaporation over a given time step.
   !
   USE consts
   USE enums
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Function and Dummy argument declarations
   !
   REAL :: node_getlosses
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: Tstep
   !
   ! End of declarations
   !
   !real(kind=dp) :: storage_getLosses
   !node_getLosses = storage_getLosses(j, tStep)         !(5.0.019 - LR)
   IF (NOde(J)%datatype/=E_STORAGE) node_getlosses = 0.0
END FUNCTION node_getlosses


!!=============================================================================
!!                   J U N C T I O N   M E T H O D S
!!=============================================================================
!
!int junc_readParams(int j, int k, char* tok(), int ntoks)
!!
!!  Input:   j = node index
!!           k = junction index
!!           tok() = array of string tokens
!!           ntoks = number of tokens
!!  Output:  returns an error message
!!  Purpose: reads a junction's properties from a tokenized line of input.
!!
!!  Format of input line is:
!!     nodeID  elev  maxDepth  initDepth  surDepth  aPond
!{
!    int    i
!    double x(6)
!    char*  id
!
!    if ( ntoks < 2 ) return error_setInpError(ERR_ITEMS, "")
!    id = project_findID(NODE, tok(0))
!    if ( id == NULL ) return error_setInpError(ERR_NAME, tok(0))
!
!    ! --- parse invert elev., max. depth, init. depth, surcharged depth,
!    !     & ponded area values
!    for ( i = 1 i <= 5 i++ )
!    {
!        x(i-1) = 0.0
!        if ( i < ntoks )
!        {
!            if ( ! getDouble(tok(i), &x(i-1)) )
!                return error_setInpError(ERR_NUMBER, tok(i))
!        }
!    }
!
!    ! --- check for non-negative values (except for invert elev.)
!    for ( i = 1 i <= 4 i++ )
!    {
!        if ( x(i) < 0.0 ) return error_setInpError(ERR_NUMBER, tok(i+1))
!    }
!
!    ! --- add parameters to junction object
!    Node(j).ID = id
!    node_setParams(j, JUNCTION, k, x)
!    return 0
!}
!
!
!!=============================================================================
!!                   S T O R A G E   M E T H O D S
!!=============================================================================
!
!int storage_readParams(int j, int k, char* tok(), int ntoks)
!!
!!  Input:   j = node index
!!           k = storage unit index
!!           tok() = array of string tokens
!!           ntoks = number of tokens
!!  Output:  returns an error message
!!  Purpose: reads a storage unit's properties from a tokenized line of input.
!!
!!  Format of input line is:
!!     nodeID  elev  maxDepth  initDepth  FUNCTIONAL  a1  a2  a0  aPond  fEvap
!!     nodeID  elev  maxDepth  initDepth  TABULAR     curveID  aPond  fEvap
!!
!{
!    int    i, m, n
!    double x(9)
!    char*  id
!
!    ! --- get ID name
!    if ( ntoks < 6 ) return error_setInpError(ERR_ITEMS, "")
!    id = project_findID(NODE, tok(0))
!    if ( id == NULL ) return error_setInpError(ERR_NAME, tok(0))
!
!    ! --- get invert elev, max. depth, & init. depth
!    for ( i = 1 i <= 3 i++ )
!    {
!        if ( ! getDouble(tok(i), &x(i-1)) )
!            return error_setInpError(ERR_NUMBER, tok(i))
!    }
!
!    ! --- get surf. area relation type
!    m = findmatch(tok(4), RelationWords)
!    if ( m < 0 ) return error_setInpError(ERR_KEYWORD, tok(4))
!    x(3) = 0.0                        ! a1
!    x(4) = 0.0                        ! a2
!    x(5) = 0.0                        ! a0
!    x(6) = -1.0                       ! curveID
!    x(7) = 0.0                        ! aPond
!    x(8) = 0.0                        ! fEvap
!
!    ! --- get surf. area function coeffs.
!    if ( m == FUNCTIONAL )
!    {
!        for (i=5 i<=7 i++)
!        {
!            if ( i < ntoks )
!            {
!                if ( ! getDouble(tok(i), &x(i-2)) )
!                    return error_setInpError(ERR_NUMBER, tok(i))
!            }
!        }
!        n = 8
!    }
!
!    ! --- get surf. area curve name
!    else
!    {
!        m = project_findObject(CURVE, tok(5))
!        if ( m < 0 ) return error_setInpError(ERR_NAME, tok(5))
!        x(6) = m
!        n = 6
!    }
!
!    ! --- get ponded area if present
!    if ( ntoks > n)
!    {
!        if ( ! getDouble(tok(n), &x(7)) )
!            return error_setInpError(ERR_NUMBER, tok(n))
!        n++
!    }
!
!    ! --- get evaporation fraction if present
!    if ( ntoks > n )
!    {
!        if ( ! getDouble(tok(n), &x(8)) )
!            return error_setInpError(ERR_NUMBER, tok(n))
!        n++                                                                   !(5.0.015 - LR)
!    }
!
!    ! --- add parameters to storage unit object
!    Node(j).ID = id
!    node_setParams(j, STORAGE, k, x)
!
!    ! --- read infiltration parameters if present
!    if ( ntoks > n ) return storage_readInfilParams(j, tok, ntoks, n)         !(5.0.015 - LR)
!    return 0
!}
!
!!=============================================================================
!
!!!  New function added to release 5.0.015  !!                              !(5.0.015 - LR)
!
!int storage_readInfilParams(int j, char* tok(), int ntoks, int n)
!{
!    int       i, k
!    double    x(3)
!    TGrnAmpt* infil
!
!    ! --- read Grenn-Ampt infiltration parameters from input tokens
!    if ( ntoks < n + 3 ) return error_setInpError(ERR_ITEMS, "")
!    for (i = 0 i < 3 i++)
!    {
!        if ( ! getDouble(tok(n+i), &x(i)) )
!            return error_setInpError(ERR_NUMBER, tok(n+i))
!    }
!
!    ! --- create a Green-Ampt infiltration object for the storage node
!    k = Node(j).subIndex
!    infil = Storage(k).infil
!    if ( infil == NULL )
!    {
!        infil = (TGrnAmpt *) malloc(sizeof(TGrnAmpt))
!        if ( infil == NULL ) return error_setInpError(ERR_MEMORY, "")
!        Storage(k).infil = infil
!    }
!
!    ! --- add the infiltration parameters to the Green-Ampt object
!    if ( !grnampt_setParams(infil, x) ) return error_setInpError(ERR_NUMBER, "")
!    return 0
!}
!
!!=============================================================================
!
!double storage_getDepth(int j, double v)
!!
!!  Input:   j = node index
!!           v = volume (ft3)
!!  Output:  returns depth of water at a storage node (ft)
!!  Purpose: computes a storage node's water depth from its volume.
!!
!{
!    int    k = Node(j).subIndex
!    int    i = Storage(k).aCurve
!    double d, e
!
!    ! --- return max depth if a max. volume has been computed
!    !     and volume is > max. volume
!    if ( Node(j).fullVolume > 0.0
!    &&   v >= Node(j).fullVolume ) return Node(j).fullDepth
!    if ( v == 0.0 ) return 0.0
!
!    ! --- use tabular area v. depth curve
!    if ( i >= 0 )
!        return table_getInverseArea(&Curve(i), v*UCF(VOLUME)) / UCF(LENGTH)
!
!    ! --- use functional area v. depth relation
!    else
!    {
!        v *= UCF(VOLUME)
!        if ( Storage(k).aExpon == 0.0 )
!        {
!            d = v / (Storage(k).aConst + Storage(k).aCoeff)
!        }
!        else if ( Storage(k).aConst == 0.0 )
!        {
!            e = 1.0 / (Storage(k).aExpon + 1.0)
!            d = pow(v / (Storage(k).aCoeff * e), e)
!        }
!        else
!        {
!            Kstar = k
!            Vstar = v
!            d = v / (Storage(k).aConst + Storage(k).aCoeff)
!            findroot_Newton(0.0, Node(j).fullDepth*UCF(LENGTH), &d,
!                            0.001, storage_getVolDiff)
!        }
!        d /= UCF(LENGTH)
!        if ( d > Node(j).fullDepth ) d = Node(j).fullDepth
!        return d
!    }
!}
!
!!=============================================================================
!
!void  storage_getVolDiff(double y, double* f, double* df)
!!
!!  Input:   y = depth of water (ft)
!!  Output:  f = volume of water (ft3)
!!           df = dVolume/dDepth (ft2)
!!  Purpose: computes volume and its derivative with respect to depth
!!           at storage node Kstar using the node's area versus depth function.
!!
!{
!    double e = Storage(Kstar).aExpon + 1.0
!    double v = Storage(Kstar).aConst * y + Storage(Kstar).aCoeff /
!               e * pow(y, e)
!    *f = v - Vstar
!    *df = Storage(Kstar).aConst + Storage(Kstar).aCoeff * pow(y, e-1.0)
!}
!
!!=============================================================================
!
!double storage_getVolume(int j, double d)
!!
!!  Input:   j = node index
!!           d = depth (ft)
!!  Output:  returns volume of stored water (ft3)
!!  Purpose: computes a storage node's water volume from its depth.
!!
!{
!    int    k = Node(j).subIndex
!    int    i = Storage(k).aCurve
!    double v
!
!    ! --- return full volume if depth >= max. depth
!    if ( d == 0.0 ) return 0.0
!    if ( d >= Node(j).fullDepth                                                !(5.0.016 - LR)
!    &&   Node(j).fullVolume > 0.0 ) return Node(j).fullVolume
!
!    ! --- use table integration if area v. depth table exists
!    if ( i >= 0 )
!        return table_getArea(&Curve(i), d*UCF(LENGTH)) / UCF(VOLUME)          !(5.0.010 - LR)
!/*
!    {
!        v = table_getArea(&Curve(i), d*UCF(LENGTH)) / UCF(VOLUME)
!        if ( v  < 1.e-6 ) return 0.0
!        if ( Node(j).fullVolume > 0.0 ) v = MIN(v, Node(j).fullVolume)
!        return v
!    }
!*/
!    ! --- otherwise use functional area v. depth relation
!    else
!    {
!        d *= UCF(LENGTH)
!        v = Storage(k).aConst * d
!        v += Storage(k).aCoeff / (Storage(k).aExpon+1.0) *
!             pow(d, Storage(k).aExpon+1.0)
!        return v / UCF(VOLUME)
!    }
!}
!
!=============================================================================

FUNCTION storage_getsurfarea(J, D)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           d = depth (ft)
   !  Output:  returns surface area (ft2)
   !  Purpose: computes a storage node's surface area from its water depth.
   !
   USE headers
   USE swmm5futil
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Function and Dummy argument declarations
   !
   REAL(KIND=REAL64) :: storage_getsurfarea
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: D
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: area
   INTEGER :: i, k
   !
   ! End of declarations
   !
   k = NOde(J)%subindex
   i = STorage(k)%acurve
   IF (i < 0) THEN
      !area = table_lookupEx(Curve(i), d*UCF(LENGTH))
      IF (STorage(k)%aexpon == 0.0) THEN
         area = STorage(k)%aconst + STorage(k)%acoeff
      ELSE
         area = STorage(k)%aconst + STorage(k)%acoeff * ( &
               (NOde(J)%newdepth * ucf(LENGTH))**STorage(k) &
               & %aexpon)
      END IF
   END IF
   storage_getsurfarea = area / ucf(LENGTH) / ucf(LENGTH)
END FUNCTION storage_getsurfarea


!
!!=============================================================================
!
!double storage_getOutflow(int j, int i)
!!
!!  Input:   j = node index
!!           i = link index
!!  Output:  returns flow from storage node into conduit link (cfs)
!!  Purpose: finds outflow from a storage node into its connecting conduit link
!!           ( non-conduit links have their own getInflow functions).
!!
!{
!    int    k
!    double a, y
!
!    ! --- link must be a conduit
!    if ( arrLink(i)%datatype != CONDUIT ) return 0.0
!
!    ! --- find depth of water in conduit
!    y = Node(j).newDepth - arrLink(i).offset1                                    !(5.0.012 - LR)
!
!    ! --- return 0 if conduit empty or full flow if full
!    if ( y <= 0.0 ) return 0.0
!    if ( y >= arrLink(i).xsect.yFull ) return arrLink(i).qFull
!
!    ! --- if partially full, return normal flow
!    k = arrLink(i).subIndex
!    a = xsect_getAofY(&arrLink(i).xsect, y)
!    return Conduit(k).beta * xsect_getSofA(&arrLink(i).xsect, a)
!}
!
!=============================================================================

!  This function was re-written for release 5.0.019.  !!                    (5.0.019 - LR)

!real(kind=REAL64) function storage_getLosses(int j, double tStep)
!!
!!  Input:   j = node index
!!           tStep = time step (sec)
!!  Output:  returns volume of water evaporated & infiltrated (ft3)
!!  Purpose: computes volume of water evaporated & infiltrated from a storage
!!           node over a given time step.
!!
!    integer, intent(in) :: j
!    real(kind=dp), intent(in) :: tStep
!    real(kind=dp) :: depth
!    real(kind=dp) ::  area = 0.0
!    real(kind=dp) ::  area0 = 0.0
!    real(kind=dp) ::  evapRate
!    real(kind=dp) ::  evapLoss = 0.0
!    real(kind=dp) ::  infilLoss = 0.0
!    real(kind=dp) ::  totalLoss = 0.0
!    real(kind=dp) ::  maxLoss
!    TGrnAmpt* infil
!
!    ! --- adjust evaporation rate for storage unit's evaporation potential
!    evapRate = Evap.rate * Storage(Node(j).subIndex).fEvap
!    if ( evapRate > 0.0 )
!    {
!        ! --- find surface area available for evaporation
!        depth = Node(j).oldDepth
!        if ( depth > FUDGE ) area += storage_getSurfArea(j, depth)
!        depth = Node(j).newDepth
!        if ( depth > FUDGE ) area += storage_getSurfArea(j, depth)
!
!        ! --- compute evaporation loss over average area
!        evapLoss = 0.5 * area * evapRate * tStep
!    }
!
!    ! --- compute infiltration loss
!    infil = Storage(Node(j).subIndex).infil
!    if (infil)
!    {
!        ! --- find average depth over time step
!        depth = 0.5 * (Node(j).oldDepth + Node(j).newDepth)
!
!        ! --- get surface area at avg. depth and at bottom of unit
!        area0 = storage_getSurfArea(j, 0.0)
!        area = area0
!        if ( depth > FUDGE ) area = storage_getSurfArea(j, depth)
!        if ( area > 0.0 )
!        {
!            ! --- get average depth assuming sloped sides
!            depth = depth / 2.0 * (1.0 + area0/area)
!
!            ! --- compute infil. loss considering ponded depth
!            infilLoss = grnampt_getInfil(infil, tStep, 0.0, depth) *
!                        area * tStep
!        }
!    }
!
!    ! --- compute total loss
!    totalLoss = evapLoss + infilLoss
!    maxLoss = 0.5 * (Node(j).oldVolume + Node(j).newVolume)
!    if ( totalLoss > 0.0 )
!    {
!        if ( totalLoss > maxLoss )
!        {
!            evapLoss = (evapLoss / totalLoss) * maxLoss
!            totalLoss = maxLoss
!        }
!    }
!    Storage(Node(j).subIndex).evapLoss = evapLoss
!    Storage(Node(j).subIndex).losses = totalLoss
!    return totalLoss
!end function storage_getLosses
!
!!=============================================================================
!!                   D I V I D E R   M E T H O D S
!!=============================================================================
!
!int divider_readParams(int j, int k, char* tok(), int ntoks)
!!
!!  Input:   j = node index
!!           k = divider index
!!           tok() = array of string tokens
!!           ntoks = number of tokens
!!  Output:  returns an error message
!!  Purpose: reads a flow divider's properties from a tokenized line of input.
!!
!!  Format of input line is:
!!    nodeID  elev  divLink  TABULAR  curveID (optional params)
!!    nodeID  elev  divLink  OVERFLOW (optional params)
!!    nodeID  elev  divLink  CUTOFF  qCutoff (optional params)
!!    nodeID  elev  divLink  WEIR    qMin  dhMax  cWeir (optional params)
!!  where optional params are:
!!    maxDepth  initDepth  surDepth  aPond
!!
!{
!    int    i, m, m1, m2, n
!    double x(11)
!    char*  id
!
!    ! --- get ID name
!    if ( ntoks < 4 ) return error_setInpError(ERR_ITEMS, "")
!    id = project_findID(NODE, tok(0))
!    if ( id == NULL ) return error_setInpError(ERR_NAME, tok(0))
!
!    ! --- get invert elev.
!    if ( ! getDouble(tok(1), &x(0)) ) return error_setInpError(ERR_NUMBER, tok(1))
!
!    ! --- initialize parameter values
!    for ( i=1 i<11 i++) x(i) = 0.0
!
!    ! --- check if no diverted link supplied
!    if ( strlen(tok(2)) == 0 || strcmp(tok(2), "*") == 0 ) x(1) = -1.0
!
!    ! --- otherwise get index of diverted link
!    else
!    {
!        m1 = project_findObject(LINK, tok(2))
!        if ( m1 < 0 ) return error_setInpError(ERR_NAME, tok(2))
!        x(1) = m1
!    }
!
!    ! --- get divider type
!        n = 4
!    m1 = findmatch(tok(3), DividerTypeWords)
!    if ( m1 < 0 ) return error_setInpError(ERR_KEYWORD, tok(3))
!    x(2) = m1
!
!    ! --- get index of flow diversion curve for Tabular divider
!    x(3) = -1
!    if ( m1 == TABULAR_DIVIDER )
!    {
!        if ( ntoks < 5 ) return error_setInpError(ERR_ITEMS, "")
!        m2 = project_findObject(CURVE, tok(4))
!        if ( m2 < 0 ) return error_setInpError(ERR_NAME, tok(4))
!        x(3) = m2
!        n = 5
!    }
!
!    ! --- get cutoff flow for Cutoff divider
!    if ( m1 == CUTOFF_DIVIDER )
!    {
!        if ( ntoks < 5 ) return error_setInpError(ERR_ITEMS, "")
!        if ( ! getDouble(tok(4), &x(4)) )
!            return error_setInpError(ERR_NUMBER, tok(4))
!        n = 5
!    }
!
!    ! --- get qmin, dhMax, & cWeir for Weir divider
!    if ( m1 == WEIR_DIVIDER )
!    {
!        if ( ntoks < 7 ) return error_setInpError(ERR_ITEMS, "")
!        for (i=4 i<7 i++)
!             if ( ! getDouble(tok(i), &x(i)) )
!                 return error_setInpError(ERR_NUMBER, tok(i))
!        n = 7
!    }
!
!    ! --- no parameters needed for Overflow divider
!    if ( m1 == OVERFLOW_DIVIDER ) n = 4
!
!    ! --- retrieve optional full depth, init. depth, surcharged depth
!    !      & ponded area
!    m = 7
!    for (i=n i<ntoks && m<11 i++)
!    {
!        if ( ! getDouble(tok(i), &x(m)) )
!        {
!            return error_setInpError(ERR_NUMBER, tok(i))
!        }
!        m++
!    }
!
!    ! --- add parameters to data base
!    Node(j).ID = id
!    node_setParams(j, DIVIDER, k, x)
!    return 0
!}
!
!!=============================================================================
!
!void  divider_validate(int j)
!!
!!  Input:   j = node index
!!  Output:  none
!!  Purpose: validates a flow divider's properties.
!!
!{
!    int i, k
!
!    ! --- check that diverted link is attached to divider
!    k = Node(j).subIndex
!    i = Divider(k).link
!    if ( i < 0 || ( arrLink(i).node1 != j && arrLink(i).node2 != j) )                !(5.0.010 -
! LAR)
!    {
!        report_writeErrorMsg(ERR_DIVIDER_LINK, Node(j).ID)
!    }
!
!    ! --- validate parameters supplied for weir-type divider
!    if ( Divider(k)%datatype == WEIR_DIVIDER )
!    {
!        if ( Divider(k).dhMax <= 0.0 || Divider(k).cWeir <= 0.0 )
!            report_writeErrorMsg(ERR_WEIR_DIVIDER, Node(j).ID)
!        else
!        {
!            ! --- find flow when weir is full
!            Divider(k).qMax = Divider(k).cWeir * pow(Divider(k).dhMax, 1.5)
!                              / UCF(FLOW)
!            if ( Divider(k).qMin > Divider(k).qMax )
!                report_writeErrorMsg(ERR_WEIR_DIVIDER, Node(j).ID)
!        }
!    }
!}
!
!!=============================================================================
!
!double divider_getOutflow(int j, int k)
!!
!!  Input:   j = node index
!!           k = index of diversion link
!!  Output:  returns diverted flow rate (cfs)
!!  Purpose: computes flow sent through divider node into its diversion link.
!!
!!  NOTE: requires that links be previously sorted so that the non-diversion
!!        link always gets evaluated before the diversion link
!{
!    int    i                     ! index of divider node
!    int    m                     ! index of diverted flow table
!    double qIn                   ! inflow to divider
!    double qOut                  ! diverted outflow
!    double f                     ! fraction of weir divider full
!
!    qIn = Node(j).inflow + Node(j).overflow
!    i = Node(j).subIndex
!    switch ( Divider(i)%datatype )
!    {
!      case CUTOFF_DIVIDER:
!        if ( qIn <= Divider(i).qMin ) qOut = 0.0
!        else qOut = qIn - Divider(i).qMin
!        break
!
!      case OVERFLOW_DIVIDER:
!        ! --- outflow sent into non-diversion link is simply node's inflow
!        if ( k != Divider(i).link ) qOut = qIn
!
!        ! --- diversion link receives any excess of node's inflow and
!        !     outflow sent previously into non-diversion link
!        else qOut = qIn - Node(j).outflow
!        if ( qOut < FLOW_TOL ) qOut = 0.0
!        return qOut
!
!      case WEIR_DIVIDER:
!        ! --- no flow if inflow < qMin
!        if ( qIn <= Divider(i).qMin ) qOut = 0.0
!
!        ! --- otherwise use weir eqn.
!        else
!        {
!            ! --- find fractional depth of flow over weir
!            f = (qIn - Divider(i).qMin) /
!                (Divider(i).qMax - Divider(i).qMin)
!
!            ! --- if weir surcharged, use orifice eqn.
!            if ( f > 1.0 ) qOut = Divider(i).qMax * sqrt(f)
!
!            ! --- otherwise use weir eqn.
!            else qOut = Divider(i).cWeir *
!                        pow(f*Divider(i).dhMax, 1.5) / UCF(FLOW)
!        }
!        break
!
!      case TABULAR_DIVIDER:
!        m = Divider(i).flowCurve
!        if ( m >= 0 )
!            qOut = table_lookup(&Curve(m), qIn * UCF(FLOW)) / UCF(FLOW)
!        else qOut = 0.0
!        break
!
!      default: qOut = 0.0
!    }
!
!    ! --- make sure outflow doesn't exceed inflow
!    if ( qOut > qIn ) qOut = qIn
!
!    ! --- if link k not the diversion link, then re-define qOut as
!    !     the undiverted flow
!    if ( k != Divider(i).link )
!    {
!        qOut = qIn - qOut
!    }
!    return qOut
!}
!
!
!!=============================================================================
!!                    O U T F A L L   M E T H O D S
!!=============================================================================
!
!int outfall_readParams(int j, int k, char* tok(), int ntoks)
!!
!!  Input:   j = node index
!!           k = outfall index
!!           tok() = array of string tokens
!!           ntoks = number of tokens
!!  Output:  returns an error message
!!  Purpose: reads an outfall's properties from a tokenized line of input.
!!
!!  Format of input line is:
!!    nodeID  elev  FIXED  fixedStage (flapGate)
!!    nodeID  elev  TIDAL  curveID (flapGate)
!!    nodeID  elev  TIMESERIES  tseriesID (flapGate)
!!    nodeID  elev  FREE (flapGate)
!!    nodeID  elev  NORMAL (flapGate)
!!
!{
!    int    i, m, n
!    double x(6)
!    char*  id
!
!    if ( ntoks < 3 ) return error_setInpError(ERR_ITEMS, "")
!    id = project_findID(NODE, tok(0))                      ! node ID
!    if ( id == NULL )
!        return error_setInpError(ERR_NAME, tok(0))
!    if ( ! getDouble(tok(1), &x(0)) )                       ! invert elev.
!        return error_setInpError(ERR_NUMBER, tok(1))
!    i = findmatch(tok(2), OutfallTypeWords)               ! outfall type
!    if ( i < 0 ) return error_setInpError(ERR_KEYWORD, tok(2))
!    x(1) = i                                              ! outfall type
!    x(2) = 0.0                                            ! fixed stage
!    x(3) = -1.                                            ! tidal curve
!    x(4) = -1.                                            ! tide series
!    x(5) = 0.                                             ! flap gate
!    n = 4
!    if ( i >= FIXED_OUTFALL )
!    {
!        if ( ntoks < 4 ) return error_setInpError(ERR_ITEMS, "")
!        n = 5
!        switch ( i )
!        {
!        case FIXED_OUTFALL:                                ! fixed stage
!          if ( ! getDouble(tok(3), &x(2)) )
!              return error_setInpError(ERR_NUMBER, tok(3))
!          break
!        case TIDAL_OUTFALL:                                ! tidal curve
!          m = project_findObject(CURVE, tok(3))
!          if ( m < 0 ) return error_setInpError(ERR_NAME, tok(3))
!          x(3) = m
!          break
!        case TIMESERIES_OUTFALL:                           ! stage time series
!          m = project_findObject(TSERIES, tok(3))
!          if ( m < 0 ) return error_setInpError(ERR_NAME, tok(3))
!          x(4) = m
!          Tseries(m).refersTo = TIMESERIES_OUTFALL                            !(5.0.019 - LR)
!        }
!    }
!    if ( ntoks == n )
!    {
!        m = findmatch(tok(n-1), NoYesWords)               ! flap gate
!        if ( m < 0 ) return error_setInpError(ERR_KEYWORD, tok(n-1))
!        x(5) = m
!    }
!    Node(j).ID = id
!    node_setParams(j, OUTFALL, k, x)
!    return 0
!}
!
!!=============================================================================
!
SUBROUTINE outfall_setoutletdepth(J, Ynorm, Ycrit, Z)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           yNorm = normal flow depth in outfall conduit (ft)
   !           yCrit = critical flow depth in outfall conduit (ft)
   !           z = height to outfall conduit invert (ft)
   !  Output:  none
   !  Purpose: sets water depth at an outfall node.

   USE headers
   USE swmm5futil
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: J
   REAL(KIND=REAL64), INTENT(IN) :: Ynorm
   REAL(KIND=REAL64), INTENT(IN) :: Ycrit
   REAL(KIND=REAL64), INTENT(IN) :: Z
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: currentdate, mycrit, stage, x, ynew
   INTEGER :: i, k
   !
   ! End of declarations
   !

   ! x,y values in table
   ! new depth above invert elev. (ft)
   ! water elevation at outfall (ft)
   ! table index
   ! outfall index
   mycrit = Ycrit ! current date/time in days
   i = NOde(J)%subindex
   SELECT CASE (OUtfall(i)%datatype)
   CASE (FREE_OUTFALL)
      IF (Z > 0.0) THEN
         NOde(J)%newdepth = 0.0
      ELSE
         NOde(J)%newdepth = min(Ynorm, mycrit)
      END IF
      RETURN

   CASE (NORMAL_OUTFALL)
      IF (Z > 0.0) THEN
         NOde(J)%newdepth = 0.0
      ELSE
         NOde(J)%newdepth = Ynorm
      END IF
      RETURN

   CASE (FIXED_OUTFALL)
      stage = OUtfall(i)%fixedstage
      !break
   CASE (TIDAL_OUTFALL)
      k = OUtfall(i)%tidecurve
      !call table_getFirstEntry(Curve(k), x, y) !all 3 args are inout
      currentdate = NEwroutingtime / MSECPERDAY
      x = x + (currentdate - floor(currentdate)) * 24.0
      !stage = table_lookup(Curve(k), x) / UCF(LENGTH)  !Curve(k) inout   !(5.0.012 - LR)
      !break
   CASE (TIMESERIES_OUTFALL)
      k = OUtfall(i)%stageseries
      currentdate = STartdatetime + NEwroutingtime / MSECPERDAY
      !stage = table_tseriesLookup(Tseries(k), currentDate, .TRUE.) / UCF(LENGTH)  !(5.0.012 - LR)
      !break
   CASE DEFAULT
      stage = NOde(J)%invertelev
   END SELECT

   ! --- now determine depth at node given outfall stage elev.

   ! --- let critical flow depth be min. of critical & normal depth
   mycrit = min(mycrit, Ynorm)

   ! --- if elev. of critical depth is below outfall stage elev. then
   !     the outfall stage determines node depth
   IF (mycrit + Z + NOde(J)%invertelev < stage) THEN
      ynew = stage - NOde(J)%invertelev
      ! --- otherwise if the outfall conduit lies above the outfall invert
   ELSE IF (Z > 0.0) THEN
      ! --- if the outfall stage lies below the bottom of the outfall
      !     conduit then the result is distance from node invert to stage
      IF (stage < NOde(J)%invertelev + Z) THEN
         ynew = max(0.0_REAL64, (stage - NOde(J)%invertelev))
         ! --- otherwise stage lies between bottom of conduit and critical
         !     depth in conduit so result is elev. of critical depth
      ELSE
         ynew = Z + mycrit
      END IF
      ! --- and for case where there is no conduit offset and outfall stage
      !     lies below critical depth, then node depth = critical depth
   ELSE
      ynew = mycrit
   END IF
   NOde(J)%newdepth = ynew
END SUBROUTINE outfall_setoutletdepth
