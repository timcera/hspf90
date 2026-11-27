!-----------------------------------------------------------------------------
!   qualrout.c
!
!   Project:  EPA SWMM5
!   Version:  5.0
!   Date:     6/19/07   (Build 5.0.010)
!             1/21/09   (Build 5.0.014)
!             10/7/09   (Build 5.0.017)
!   Author:   L. Rossman
!
!   Water quality routing functions.
!
!   ===============================================================
!   NOTE: This module was completely re-written for release 5.0.014
!   ===============================================================
!
!-----------------------------------------------------------------------------
!#define _CRT_SECURE_NO_DEPRECATE
!
!#include <stdio.h>
!#include <stdlib.h>
!#include <math.h>
!#include "headers.h"

!-----------------------------------------------------------------------------
!  External functions (declared in funcs.h)
!-----------------------------------------------------------------------------
!  qualrout_execute         (called by routing_execute)
!  qualrout_getCstrQual     (called by getPondedQual in subcatch.c)

!-----------------------------------------------------------------------------
!  Function declarations
!-----------------------------------------------------------------------------
!static void  findLinkMassFlow(int i)
!static void  findNodeQual(int j)
!static void  findLinkQual(int i, double tStep)
!static void  findSFLinkQual(int i, double tStep)                              !(5.0.017 - LR)
!static void  findStorageQual(int j, double tStep)
!static void  updateHRT(int j, double v, double q, double tStep)
!static double getReactedQual(int p, double c, double v1, double tStep)        !(5.0.017 - LR)
!static double getMixedQual(double c, double v1, double wIn, double qIn,        !(5.0.017 - LR)
!              double tStep)                                                   !(5.0.017 - LR)
!=============================================================================

SUBROUTINE qualrout_execute(Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   tStep = routing time step (sec)
   !  Output:  none
   !  Purpose: routes water quality constituents through the drainage
   !           network over the current time step.
   !
   USE headers
   USE treatmnt
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Dummy argument declarations
   !
   REAL(KIND=REAL64), INTENT(IN) :: Tstep
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   REAL(KIND=REAL64) :: qin, vavg
   EXTERNAL findlinkmassflow, findlinkqual, findnodequal, findstoragequal
   !
   ! End of declarations
   !

   ! --- find mass flow each link contributes to its downstream node
   DO i = 1, NObjects(LINK)
      CALL findlinkmassflow(i)
   END DO

   ! --- find new water quality concentration at each node
   DO j = 1, NObjects(E_NODE)
      ! --- get node inflow and average volume
      qin = NOde(j)%inflow
      vavg = (NOde(j)%oldvolume + NOde(j)%newvolume) / 2.0

      ! --- save inflow concentrations if treatment applied
      IF (associated(NOde(j)%treatment)) THEN
         IF (qin < ZERO) qin = 0.0
         CALL treatmnt_setinflow(qin, NOde(j)%newqual)
      END IF

      ! --- find new quality at the node
      IF (NOde(j)%datatype == E_STORAGE .OR. NOde(j)%oldvolume > FUDGE) THEN
         CALL findstoragequal(j, Tstep)
      ELSE
         CALL findnodequal(j)
      END IF

      ! --- apply treatment to new quality values
      IF (associated(NOde(j)%treatment) .AND. NOde(j)%newdepth > FUDGE) THEN !(5.0.017 - LR)
         !call treatmnt_treat(j, qIn, vAvg, tStep)
      END IF
   END DO

   ! --- find new water quality in each link
   DO i = 1, NObjects(LINK)
      CALL findlinkqual(i, Tstep)
   END DO
END SUBROUTINE qualrout_execute


!!=============================================================================
!
!double qualrout_getCstrQual(double c, double v, double wIn, double qIn,
!                            double kDecay, double tStep)
!!
!!  Input:   c = pollutant concentration at start of time step (mass/ft3)
!!           v = average volume over time step (ft3)
!!           wIn = mass inflow rate (mass/sec)
!!           qIn = inflow rate (cfs)
!!           kDecay = first-order decay coeff. (1/sec)
!!           tStep = time step (sec)
!!  Output:  returns pollutant concentration at end of time step (mass/ft3)
!!  Purpose: finds pollutant concentration within a CSTR volume
!{
!    double f
!    if ( v < ZERO ) return 0.0
!    f = (qIn/v + kDecay)*tStep
!    if ( f <= ZERO || f > 15.0 ) return c
!    else f = exp(-f)
!    c = c*f
!    if ( qIn > ZERO ) c = c + wIn/qIn*(1.0-f)
!    return c
!}
!
!!=============================================================================
!
!!!  New function added to release 5.0.017. !!                              !(5.0.017 - LR)
!
FUNCTION getmixedqual(C, V1, Win, Qin, Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   c = pollutant concentration at start of time step (mass/ft3)
   !           v1 = volume at start of time step (ft3)
   !           wIn = mass inflow rate (mass/sec)
   !           qIn = flow inflow rate (cfs)
   !           tStep = time step (sec)
   !  Output:  returns pollutant concentration at end of time step (mass/ft3)
   !  Purpose: finds pollutant concentration within a completely mixed volume
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Function and Dummy argument declarations
   !
   REAL(KIND=REAL64) :: getmixedqual
   REAL(KIND=REAL64), INTENT(IN) :: C
   REAL(KIND=REAL64), INTENT(IN) :: V1
   REAL(KIND=REAL64), INTENT(IN) :: Win
   REAL(KIND=REAL64), INTENT(IN) :: Qin
   REAL(KIND=REAL64), INTENT(IN) :: Tstep
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: cin, cmax, myc, vin
   !
   ! End of declarations
   !

   myc = C

   ! --- compute concentration of any inflow
   IF (Qin <= ZERO) THEN
      getmixedqual = myc
   ELSE
      vin = Qin * Tstep
      cin = Win * Tstep / vin

      ! --- find limit on final concentration
      cmax = max(myc, cin)

      ! --- mix inflow with reacted contents
      myc = (myc * V1 + Win * Tstep) / (V1 + vin)
      myc = min(myc, cmax)
      myc = max(myc, 0.0_REAL64)
      getmixedqual = myc
   END IF
END FUNCTION getmixedqual


!
!!=============================================================================
!
SUBROUTINE findlinkmassflow(I)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   i = link index
   !  Output:  none
   !  Purpose: adds constituent mass flow out of link to the total
   !           accumulation at the link's downstream node.
   !
   !  Note:    Node().newQual(), the accumulator variable, already contains
   !           contributions from runoff and other external inflows from
   !           calculations made in routing_execute().

   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: I
   !
   ! Local variable declarations
   !
   INTEGER :: j, p
   REAL(KIND=REAL64) :: qlink
   !
   ! End of declarations
   !

   ! --- find inflow to downstream node
   qlink = ARrlink(I)%newflow

   ! --- identify index of downstream node
   j = ARrlink(I)%node2
   IF (qlink < 0.0) j = ARrlink(I)%node1
   qlink = abs(qlink)

   ! --- add mass inflow from link to total at downstream node
   DO p = 1, NObjects(E_POLLUT)
      NOde(j)%newqual(p) = NOde(j)%newqual(p) + qlink * ARrlink(I)%oldqual(p)
   END DO
END SUBROUTINE findlinkmassflow


!
!!=============================================================================
!
SUBROUTINE findnodequal(J)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !  Output:  none
   !  Purpose: finds new quality in a node with no storage volume.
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
   INTEGER :: p
   REAL(KIND=REAL64) :: qnode
   !
   ! End of declarations
   !

   ! --- if there is flow into node then concen. = mass inflow/node flow
   qnode = NOde(J)%inflow
   IF (qnode > ZERO) THEN
      DO p = 1, NObjects(E_POLLUT)
         NOde(J)%newqual(p) = NOde(J)%newqual(p) / qnode
      END DO
   ELSE
      ! --- otherwise concen. is 0
      DO p = 1, NObjects(E_POLLUT)
         NOde(J)%newqual(p) = 0.0
      END DO
   END IF
END SUBROUTINE findnodequal


!
!!=============================================================================
!
!!!  This function was significantly modified for release 5.0.017. !!       !(5.0.017 - LR)
!
SUBROUTINE findlinkqual(I, Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   i = link index
   !           tStep = routing time step (sec)
   !  Output:  none
   !  Purpose: finds new quality in a link at end of the current time step.
   !
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: I
   REAL(KIND=REAL64), INTENT(IN) :: Tstep
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: c1, c2, qin, qout, v1, v2, win
   REAL(KIND=REAL64), EXTERNAL :: getmixedqual, getreactedqual
   INTEGER :: j, k, p
   EXTERNAL findsflinkqual
   !
   ! End of declarations
   !
   ! upstream node index
   ! conduit index
   ! pollutant index
   ! pollutant mass inflow rate (mass/sec)
   ! inflow rate (cfs)
   ! outflow rate (cfs)
   ! link volume at start of time step (ft3)
   ! link volume at end of time step (ft3)
   ! current concentration within link (mass/ft3)

   ! --- identify index of upstream node
   j = ARrlink(I)%node1
   ! new concentration within link (mass/ft3)
   IF (ARrlink(I)%newflow < 0.0) j = ARrlink(I)%node2

   ! --- link concentration equals that of upstream node when
   !     link is not a conduit or is a dummy link
   IF (ARrlink(I)%datatype/=E_CONDUIT .OR. ARrlink(I)%xsect%datatype == DUMMY) THEN
      DO p = 1, NObjects(E_POLLUT)
         ARrlink(I)%newqual(p) = NOde(j)%newqual(p)
      END DO
      RETURN
   END IF

   ! --- concentrations are zero in an empty conduit
   IF (ARrlink(I)%newdepth <= FUDGE) THEN
      DO p = 1, NObjects(E_POLLUT)
         ARrlink(I)%newqual(p) = 0.0
      END DO
      RETURN
   END IF

   ! --- Steady Flow routing requires special treatment
   IF (ROutemodel == SF) THEN
      CALL findsflinkqual(I, Tstep)
      RETURN
   END IF

   ! --- get inlet & outlet flow
   k = ARrlink(I)%subindex
   qin = abs(COnduit(k)%q1) * COnduit(k)%barrels
   qout = abs(COnduit(k)%q2) * COnduit(k)%barrels

   ! --- get starting and ending volumes
   v1 = ARrlink(I)%oldvolume
   v2 = ARrlink(I)%newvolume

   ! --- adjust inflow to compensate for volume change when inflow = outflow
   IF (qin == qout) THEN
      qin = qin + (v2 - v1) / Tstep
      qin = max(qin, 0.0_REAL64)
   END IF

   ! --- for each pollutant
   DO p = 1, NObjects(E_POLLUT)
      ! --- determine mass lost to first order decay
      c1 = ARrlink(I)%oldqual(p)
      c2 = getreactedqual(p, c1, v1, Tstep)

      ! --- mix inflow to conduit with previous contents
      win = NOde(j)%newqual(p) * qin
      c2 = getmixedqual(c2, v1, win, qin, Tstep)

      ! --- assign new concen. to link
      ARrlink(I)%newqual(p) = c2
   END DO
END SUBROUTINE findlinkqual


!
!!=============================================================================
!
!!!  New function added to release 5.0.017. !!                              !(5.0.017 - LR)
!
SUBROUTINE findsflinkqual(I, Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   i = link index
   !           tStep = routing time step (sec)
   !  Output:  none
   !  Purpose: finds new quality in a link at end of the current time step for
   !           Steady Flow routing.
   !
   USE headers
   USE modlink
   USE modmassbal
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: I
   REAL(KIND=REAL64), INTENT(IN) :: Tstep
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: c1, c2, lossrate, t, u
   INTEGER :: j, p
   !
   ! End of declarations
   !
   j = ARrlink(I)%node1
   ! --- find time of travel through conduit
   u = link_getvelocity(I, ARrlink(I)%newflow, ARrlink(I)%newdepth)
   IF (u > ZERO) THEN
      t = link_getlength(I) / u
   ELSE
      t = Tstep
   END IF

   ! --- for each pollutant
   DO p = 1, NObjects(E_POLLUT)
      ! --- conduit's quality equals upstream node quality
      c1 = NOde(j)%newqual(p)
      c2 = c1

      ! --- apply first-order decay over travel time
      IF (POllut(p)%kdecay > 0.0) THEN
         c2 = c1 * exp(-POllut(p)%kdecay * t)
         c2 = max(0.0_REAL64, c2)
         lossrate = (c1 - c2) * ARrlink(I)%newflow
         CALL massbal_addreactedmass(p, lossrate)
      END IF
      ARrlink(I)%newqual(p) = c2
   END DO
END SUBROUTINE findsflinkqual


!
!!=============================================================================
!
!!!  This function was significantly modified for release 5.0.017. !!       !(5.0.017 - LR)
!
SUBROUTINE findstoragequal(J, Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           tStep = routing time step (sec)
   !  Output:  none
   !  Purpose: finds new quality in a node with storage volume.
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
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: c1, c2, qin, v1, win
   REAL(KIND=REAL64), EXTERNAL :: getmixedqual, getreactedqual
   INTEGER :: p
   EXTERNAL updatehrt
   !
   ! End of declarations
   !
   ! pollutant index
   ! inflow rate (cfs)
   ! pollutant mass inflow rate (mass)
   ! volume at start of time step (ft3)
   ! initial pollutant concentration (mass/ft3)

   ! --- get inflow rate & initial volume
   qin = NOde(J)%inflow ! final pollutant concentration (mass/ft3)
   v1 = NOde(J)%oldvolume

   ! --- update hydraulic residence time for storage nodes
   !     (HRT can be used in treatment functions)
   IF (NOde(J)%datatype == E_STORAGE) CALL updatehrt(J, NOde(J)%oldvolume, qin, Tstep)

   ! --- for each pollutant
   DO p = 1, NObjects(E_POLLUT)
      ! --- get current concentration
      c1 = NOde(J)%oldqual(p)

      ! --- apply first order decay only if no separate treatment function
      IF ((.NOT.associated(NOde(J)%treatment))) THEN !.or. (.not.associated(Node(j)%treatment(p)%equation)) )
         c2 = getreactedqual(p, c1, v1, Tstep)
      ELSE
         c2 = c1
      END IF

      ! --- mix inflow with current contents (mass inflow rate was
      !     temporarily saved in Node(j).newQual)
      win = NOde(J)%newqual(p)
      c2 = getmixedqual(c1, v1, win, qin, Tstep)

      ! --- assign new concen. to node
      NOde(J)%newqual(p) = c2
   END DO
END SUBROUTINE findstoragequal


!
!!=============================================================================
!
SUBROUTINE updatehrt(J, V, Q, Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   j = node index
   !           v = storage volume (ft3)
   !           q = inflow rate (cfs)
   !           tStep = time step (sec)
   !  Output:  none
   !  Purpose: updates hydraulic residence time (i.e., water age) at a
   !           storage node.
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
   REAL(KIND=REAL64), INTENT(IN) :: V
   REAL(KIND=REAL64), INTENT(IN) :: Q
   REAL(KIND=REAL64), INTENT(IN) :: Tstep
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: hrt
   INTEGER :: k
   !
   ! End of declarations
   !

   k = NOde(J)%subindex
   hrt = STorage(k)%hrt

   IF (V < ZERO) THEN
      hrt = 0.0
   ELSE
      hrt = (hrt + Tstep) * V / (V + Q * Tstep)
   END IF
   STorage(k)%hrt = max(hrt, 0.0_REAL64)
END SUBROUTINE updatehrt


!
!!=============================================================================
!
!!!  New function added to release 5.0.017. !!                              !(5.0.017 - LR)
!
FUNCTION getreactedqual(P, C, V1, Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   !
   !  Input:   p = pollutant index
   !           c = initial concentration (mass/ft3)
   !           v1 = initial volume (ft3)
   !           tStep = time step (sec)
   !  Output:  none
   !  Purpose: applies a first order reaction to a pollutant over a given
   !           time step.
   !
   USE headers
   USE modmassbal
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Function and Dummy argument declarations
   !
   REAL(KIND=REAL64) :: getreactedqual
   INTEGER, INTENT(IN) :: P
   REAL(KIND=REAL64), INTENT(IN) :: C
   REAL(KIND=REAL64), INTENT(IN) :: V1
   REAL(KIND=REAL64), INTENT(IN) :: Tstep
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64) :: c2, kdecay, lossrate
   !
   ! End of declarations
   !
   kdecay = POllut(P)%kdecay

   IF (abs(kdecay - 0.0) < P_TINY) THEN
      getreactedqual = C
   ELSE
      c2 = C * (1.0 - kdecay * Tstep)
      c2 = max(0.0_REAL64, c2)
      lossrate = (C - c2) * V1 / Tstep
      CALL massbal_addreactedmass(P, lossrate)
      getreactedqual = c2
   END IF
END FUNCTION getreactedqual
