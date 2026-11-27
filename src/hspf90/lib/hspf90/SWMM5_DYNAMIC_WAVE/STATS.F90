!
!!=============================================================================
MODULE modstats
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAX_STATS = 5
   !
   ! Local variable declarations
   !
   TYPE(tlinkstats), ALLOCATABLE, DIMENSION(:) :: linkstats
   TYPE(tmaxstats), DIMENSION(MAX_STATS) :: maxcourantcrit, maxflowturns, maxmassbalerrs
   REAL(KIND=REAL64) :: maxoutfallflow, maxrunoffflow, sysoutfallflow
   REAL(KIND=REAL64), ALLOCATABLE, DIMENSION(:) :: nodeinflow, nodeoutflow
   TYPE(tnodestats), ALLOCATABLE, DIMENSION(:) :: nodestats
   TYPE(toutfallstats), ALLOCATABLE, DIMENSION(:) :: outfallstats
   TYPE(tpumpstats), ALLOCATABLE, DIMENSION(:) :: pumpstats
   TYPE(tstoragestats), ALLOCATABLE, DIMENSION(:) :: storagestats
   TYPE(tsubcatchstats), ALLOCATABLE, DIMENSION(:) :: subcatchstats
   TYPE(tsysstats) :: sysstats
   !
   ! End of declarations
   !
   !-----------------------------------------------------------------------------
   !   stats.c
   !
   !   Project:  EPA SWMM5
   !   Version:  5.0
   !   Date:     6/19/07   (Build 5.0.010)
   !             2/4/08    (Build 5.0.012)
   !             10/9/09   (Build 5.0.017)
   !             11/18/09  (Build 5.0.018)
   !             07/30/10  (Build 5.0.019)
   !             04/20/11  (Build 5.0.022)
   !   Author:   L. Rossman (EPA)
   !             R. Dickinson (CDM)
   !
   !   Simulation statistics functions.
   !-----------------------------------------------------------------------------
   !#define _CRT_SECURE_NO_DEPRECATE
   !
   !#include <stdlib.h>
   !#include <math.h>
   !#include "headers.h"

   !-----------------------------------------------------------------------------
   !  Shared variables
   !-----------------------------------------------------------------------------

   !-----------------------------------------------------------------------------
   !  Exportable variables (shared with statsrpt.c)
   !-----------------------------------------------------------------------------

   !-----------------------------------------------------------------------------
   !  Imported variables
   !-----------------------------------------------------------------------------
   !(5.0.010 - LR)
   ! defined in massbal.c

   !-----------------------------------------------------------------------------
   !  External functions (declared in funcs.h)
   !-----------------------------------------------------------------------------
   !  stats_open                    (called from swmm_start in swmm5.c)
   !  stats_close                   (called from swmm_end in swmm5.c)
   !  stats_report                  (called from swmm_end in swmm5.c)
   !  stats_updateSubcatchStats     (called from subcatch_getRunoff)
   !  stats_updateFlowStats         (called from routing_execute)
   !  stats_updateCriticalTimeCount (called from getVariableStep in dynwave.c)

   !-----------------------------------------------------------------------------
   !  Local functions
   !-----------------------------------------------------------------------------
   !static void stats_updateNodeStats(int node, double tStep, DateTime aDate)
   !static void stats_updateLinkStats(int link, double tStep, DateTime aDate)
   !static void stats_findMaxStats(void)
   !static void stats_updateMaxStats(TMaxStats maxStats(), int i, int j, double x)

CONTAINS ! defined in massbal.c
   !=============================================================================

   FUNCTION stats_open()
      !
      !  Input:   none
      !  Output:  returns an error code
      !  Purpose: opens the simulation statistics system.
      !
      USE headers
      USE report
      INTEGER :: stats_open
      !
      ! Local variable declarations
      !
      INTEGER :: j, k, lstat1, lstat2
      !
      ! End of declarations
      !

      ! --- set all pointers to NULL
      IF (allocated(NOdestats)) DEALLOCATE(NOdestats)
      IF (allocated(LInkstats)) DEALLOCATE(LInkstats)
      IF (allocated(SToragestats)) DEALLOCATE(SToragestats)
      IF (allocated(OUtfallstats)) DEALLOCATE(OUtfallstats)
      IF (allocated(PUmpstats)) DEALLOCATE(PUmpstats)
      !(5.0.012 - LR)

      ! --- allocate memory for & initialize subcatchment statistics
      IF (allocated(SUbcatchstats)) DEALLOCATE(SUbcatchstats)
      IF (NObjects(E_SUBCATCH) > 0) THEN
         ALLOCATE(SUbcatchstats(NObjects(E_SUBCATCH)), stat=lstat1)
         IF (lstat1/=0) THEN !SubcatchStats
            CALL report_writeerrormsg(ERR_MEMORY, "")
            stats_open = ERrorcode
            RETURN
         END IF
         DO j = 1, NObjects(E_SUBCATCH)
            SUbcatchstats(j)%precip = 0.0
            SUbcatchstats(j)%runon = 0.0
            SUbcatchstats(j)%EVap = 0.0
            SUbcatchstats(j)%infil = 0.0
            SUbcatchstats(j)%runoff = 0.0
            SUbcatchstats(j)%maxflow = 0.0
         END DO
      END IF

      ! --- allocate memory for node & link stats
      IF (NObjects(LINK) > 0) THEN
         ALLOCATE(NOdestats(NObjects(E_NODE)), stat=lstat1)
         ALLOCATE(LInkstats(NObjects(LINK)), stat=lstat2)
         IF (lstat1/=0 .OR. lstat2/=0) THEN !NodeStats .or. !LinkStats
            CALL report_writeerrormsg(ERR_MEMORY, "")
            stats_open = ERrorcode
            RETURN
         END IF
      END IF

      ! --- initialize node stats
      IF (allocated(NOdestats)) THEN
         !  NodeStats is allocated
         DO j = 1, NObjects(E_NODE)
            NOdestats(j)%avgdepth = 0.0
            NOdestats(j)%maxdepth = 0.0
            NOdestats(j)%maxdepthdate = STartdatetime
            NOdestats(j)%maxdepthchange = 0.0 !(5.0.012 - LR)
            NOdestats(j)%volflooded = 0.0
            NOdestats(j)%timeflooded = 0.0
            NOdestats(j)%timesurcharged = 0.0 !(5.0.012 - LR)
            NOdestats(j)%timecourantcritical = 0.0
            NOdestats(j)%totlatflow = 0.0 !(5.0.012 - LR)
            NOdestats(j)%maxlatflow = 0.0
            NOdestats(j)%maxinflow = 0.0
            NOdestats(j)%maxoverflow = 0.0
            NOdestats(j)%maxpondedvol = 0.0 !(5.0.012 - LR)
            NOdestats(j)%maxinflowdate = STartdatetime
            NOdestats(j)%maxoverflowdate = STartdatetime
         END DO
      END IF

      ! --- initialize link stats
      IF (allocated(LInkstats)) THEN
         DO j = 1, NObjects(LINK)
            LInkstats(j)%maxflow = 0.0
            LInkstats(j)%maxveloc = 0.0
            LInkstats(j)%maxdepth = 0.0
            LInkstats(j)%avgflowchange = 0.0
            LInkstats(j)%avgfroude = 0.0
            LInkstats(j)%timesurcharged = 0.0
            LInkstats(j)%timefullupstream = 0.0 !(5.0.012 - LR)
            LInkstats(j)%timefulldnstream = 0.0 !(5.0.012 - LR)
            LInkstats(j)%timefullflow = 0.0 !(5.0.012 - LR)
            LInkstats(j)%timecapacitylimited = 0.0 !(5.0.012 - LR)
            LInkstats(j)%timecourantcritical = 0.0
            DO k = 1, MAX_FLOW_CLASSES
               LInkstats(j)%timeinflowclass(k) = 0.0
            END DO
            LInkstats(j)%flowturns = 0 !(5.0.010 - LR)
            LInkstats(j)%flowturnsign = 0 !(5.0.010 - LR)
         END DO
      END IF

      ! --- allocate memory for & initialize storage unit statistics
      IF (NNodes(E_STORAGE) > 0) THEN
         ALLOCATE(SToragestats(NNodes(E_STORAGE)), stat=lstat1)
         IF (lstat1/=0) THEN
            CALL report_writeerrormsg(ERR_MEMORY, "")
            stats_open = ERrorcode
            RETURN
         ELSE
            DO j = 1, NNodes(E_STORAGE)
               SToragestats(j)%avgvol = 0.0
               SToragestats(j)%maxvol = 0.0
               SToragestats(j)%maxflow = 0.0
               SToragestats(j)%losses = 0.0 !(5.0.018-LR)
               SToragestats(j)%maxvoldate = STartdatetime
            END DO
         END IF
      END IF

      ! --- allocate memory for & initialize outfall statistics
      IF (NNodes(E_OUTFALL) > 0) THEN
         ALLOCATE(OUtfallstats(NNodes(E_OUTFALL)), stat=lstat1)
         IF (lstat1/=0) THEN
            CALL report_writeerrormsg(ERR_MEMORY, "")
            stats_open = ERrorcode
            RETURN
         ELSE
            DO j = 1, NNodes(E_OUTFALL)
               OUtfallstats(j)%avgflow = 0.0
               OUtfallstats(j)%maxflow = 0.0
               OUtfallstats(j)%totalperiods = 0
               IF (NObjects(E_POLLUT) > 0) THEN
                  !                    allocate(OutfallStats(j)%totalLoad(Nobjects(E_POLLUT)),
                  ! stat=lStat1)
                  !                    if ( lStat1 /= 0 ) then !OutfallStats(j).totalLoad
                  !                        call report_writeErrorMsg(ERR_MEMORY, '')
                  !                        stats_open = ErrorCode
                  !                        return
                  !                    end if
                  DO k = 1, NObjects(E_POLLUT)
                     IF (k <= MAX_NUM_POLLUTANTS) OUtfallstats(j)%totalload(k) = 0.0
                  END DO
                  !                else
                  !                    deallocate(OutfallStats(j)%totalLoad)
               END IF
            END DO
         END IF
      END IF

      ! --- allocate memory & initialize pumping statistics                     !(5.0.012 - LR)
      IF (NLinks(E_PUMP) > 0) THEN !(5.0.012 - LR)
         ALLOCATE(PUmpstats(NLinks(E_PUMP)), stat=lstat1) !(5.0.012 - LR)
         IF (lstat1/=0) THEN !(5.0.012 - LR)
            CALL report_writeerrormsg(ERR_MEMORY, "") !(5.0.012 - LR)
            stats_open = ERrorcode !(5.0.012 - LR)
            RETURN
         ELSE
            DO j = 1, NLinks(E_PUMP)
               PUmpstats(j)%utilized = 0.0 !(5.0.012 - LR)
               PUmpstats(j)%minflow = 0.0 !(5.0.022 - LR)
               PUmpstats(j)%avgflow = 0.0 !(5.0.012 - LR)
               PUmpstats(j)%maxflow = 0.0 !(5.0.012 - LR)
               PUmpstats(j)%VOLUME = 0.0 !(5.0.012 - LR)
               PUmpstats(j)%energy = 0.0 !(5.0.012 - LR)
               PUmpstats(j)%startups = 0 !(5.0.022 - LR)
               PUmpstats(j)%offcurvelow = 0.0 !(5.0.022 - LR)
               PUmpstats(j)%offcurvehigh = 0.0 !(5.0.022 - LR)
            END DO
         END IF !(5.0.012 - LR)
      END IF !(5.0.012 - LR)

      ! --- initialize system stats
      MAxrunoffflow = 0.0
      MAxoutfallflow = 0.0
      SYsstats%maxtimestep = 0.0
      SYsstats%mintimestep = ROutestep
      SYsstats%avgtimestep = 0.0
      SYsstats%avgstepcount = 0.0
      SYsstats%steadystatecount = 0.0

      stats_open = 0
   END FUNCTION stats_open


   !=============================================================================

   !!  This function was completely re-written !/                              !(5.0.012 - LR)

   !subroutine stats_report()
   !!
   !!  Input:   none
   !!  Output:  none
   !!  Purpose: reports simulation statistics.
   !!
   !   !use headers
   !   use report
   !   implicit none
   !
   !    ! --- report flow routing accuracy statistics
   !    if ( Nobjects(LINK) > 0 .and. RouteModel /= NO_ROUTING ) then
   !        call stats_findMaxStats()
   !        call report_writeMaxStats(MaxMassBalErrs, MaxCourantCrit, MAX_STATS)
   !        call report_writeMaxFlowTurns(MaxFlowTurns, MAX_STATS)
   !        call report_writeSysStats(SysStats) !&SysStats
   !    end if
   !
   !    ! --- report summary statistics
   !    call statsrpt_writeReport()
   !end subroutine stats_report
   !!=============================================================================

   SUBROUTINE stats_close()
      !
      !  Input:   none
      !  Output:
      !  Purpose: closes the simulation statistics system.
      !
      USE headers

      DEALLOCATE(SUbcatchstats)
      DEALLOCATE(NOdestats)
      DEALLOCATE(LInkstats)
      DEALLOCATE(SToragestats)
      !        do j=1, Nnodes(E_OUTFALL)
      !            deallocate(OutfallStats(j)%totalLoad)
      !        end do
      IF (ubound(OUtfallstats, 1) > 0) DEALLOCATE(OUtfallstats)
      DEALLOCATE(PUmpstats) !(5.0.012 - LR)
   END SUBROUTINE stats_close


   !!=============================================================================
   !
   !!!  This function was completely re-written !/                              !(5.0.012 - LR)
   !
   !void  stats_report()
   !!
   !!  Input:   none
   !!  Output:  none
   !!  Purpose: reports simulation statistics.
   !!
   !{
   !
   !    ! --- report flow routing accuracy statistics
   !    if ( Nobjects(LINK) > 0 .and. RouteModel != NO_ROUTING )
   !    {
   !        stats_findMaxStats()
   !        report_writeMaxStats(MaxMassBalErrs, MaxCourantCrit, MAX_STATS)
   !        report_writeMaxFlowTurns(MaxFlowTurns, MAX_STATS)
   !        report_writeSysStats(&SysStats)
   !    }
   !
   !    ! --- report summary statistics
   !    statsrpt_writeReport()
   !}
   !
   !!=============================================================================
   !
   !void   stats_updateSubcatchStats(int j, double rainVol, double runonVol,
   !                                 double evapVol, double infilVol,
   !                                 double runoffVol, double runoff)
   !!
   !!  Input:   j = subcatchment index
   !
   !!!  Volumes are now passed in as ft3 instead of ft3/ft2  !!                !(5.0.019 - LR)
   !
   !!           rainVol   = rainfall + snowfall volume (ft3)
   !!           runonVol  = runon volume from other subcatchments (ft3)
   !!           evapVol   = evaporation volume (ft3)
   !!           infilVol  = infiltration volume (ft3)
   !!           runoffVol = runoff volume (ft3)
   !!           runoff    = runoff rate (cfs)
   !!  Output:  none
   !!  Purpose: updates totals of runoff components for a specific subcatchment.
   !!
   !{
   !    SubcatchStats(j).precip += rainVol
   !    SubcatchStats(j).runon  += runonVol
   !    SubcatchStats(j).evap   += evapVol
   !    SubcatchStats(j).infil  += infilVol
   !    SubcatchStats(j).runoff += runoffVol
   !    SubcatchStats(j).maxFlow = MAX(SubcatchStats(j).maxFlow, runoff)
   !}
   !
   !!=============================================================================
   !
   !void  stats_updateMaxRunoff()
   !!
   !!   Input:   none
   !!   Output:  updates global variable MaxRunoffFlow
   !!   Purpose: updates value of maximum system runoff rate.
   !!
   !{
   !    int j
   !    double sysRunoff = 0.0
   !
   !    for (j=0 j<Nobjects(SUBCATCH) j++) sysRunoff += Subcatch(j).newRunoff
   !    MaxRunoffFlow = MAX(MaxRunoffFlow, sysRunoff)
   !}
   !
   !=============================================================================

   SUBROUTINE stats_updateflowstats(Tstep, Adate, Astepcount, Steadystate)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   tStep = routing time step (sec)
      !           aDate = current date/time
      !           aStepCount = # steps required to solve routing at current time period
      !           steadyState = TRUE if steady flow conditions exist
      !  Output:  none
      !  Purpose: updates various flow routing statistics at current time period.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Tstep
      REAL(KIND=REAL64), INTENT(IN) :: Adate
      INTEGER, INTENT(IN) :: Astepcount
      LOGICAL, INTENT(IN) :: Steadystate
      !
      ! Local variable declarations
      !
      INTEGER :: j
      !
      ! End of declarations
      !

      ! --- update stats only after reporting period begins
      IF (Adate < REportstart) RETURN
      SYsoutfallflow = 0.0

      ! --- update node & link stats
      DO j = 1, NObjects(E_NODE)
         CALL stats_updatenodestats(j, Tstep, Adate)
      END DO
      DO j = 1, NObjects(LINK)
         CALL stats_updatelinkstats(j, Tstep, Adate)
      END DO

      ! --- update time step stats
      !     (skip initial time step for min. value)
      IF (STepcount > 1) SYsstats%mintimestep = min(SYsstats%mintimestep, Tstep)
      SYsstats%avgtimestep = SYsstats%avgtimestep + Tstep
      SYsstats%maxtimestep = max(SYsstats%maxtimestep, Tstep)

      ! --- update iteration step count stats
      SYsstats%avgstepcount = SYsstats%avgstepcount + Astepcount

      ! --- update count of times in steady state
      IF (Steadystate) SYsstats%steadystatecount = SYsstats%steadystatecount + 1

      ! --- update max. system outfall flow
      MAxoutfallflow = max(MAxoutfallflow, SYsoutfallflow)
   END SUBROUTINE stats_updateflowstats


   !
   !!=============================================================================
   !
   !void stats_updateCriticalTimeCount(int node, int link)
   !!
   !!  Input:   node = node index
   !!           link = link index
   !!  Output:  none
   !!  Purpose: updates count of times a node or link was time step-critical.
   !!
   !{
   !    if      ( node >= 0 ) NodeStats(node).timeCourantCritical += 1.0
   !    else if ( link >= 0 ) LinkStats(link).timeCourantCritical += 1.0
   !}
   !
   !=============================================================================

   SUBROUTINE stats_updatenodestats(J, Tstep, Adate)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = node index
      !           tStep = routing time step (sec)
      !           aDate = current date/time
      !  Output:  none
      !  Purpose: updates flow statistics for a node.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Tstep
      REAL(KIND=REAL64), INTENT(IN) :: Adate
      !
      ! Local variable declarations
      !
      LOGICAL :: canpond
      REAL(KIND=REAL64) :: delta, newdepth, newvolume
      INTEGER :: k, p
      !
      ! End of declarations
      !
      IF (ALlowponding .AND. NOde(J)%pondedarea > 0.0) THEN
         !(5.0.019 - LR)
         canpond = .TRUE.
      ELSE
         canpond = .FALSE.
      END IF
      !canPond = (AllowPonding .and. Node(j).pondedArea > 0.0)               !(5.0.019 - LR)
      newvolume = NOde(J)%newvolume
      newdepth = NOde(J)%newdepth

      ! --- update depth statistics                                             !(5.0.019 - LR)
      NOdestats(J)%avgdepth = NOdestats(J)%avgdepth + newdepth
      IF (newdepth > NOdestats(J)%maxdepth) THEN
         NOdestats(J)%maxdepth = newdepth
         NOdestats(J)%maxdepthdate = Adate
      END IF
      delta = abs(newdepth - NOde(J)%olddepth) !(5.0.012 - LR)
      IF (delta > NOdestats(J)%maxdepthchange) NOdestats(J)%maxdepthchange = delta !(5.0.012 - LR)

      !!  Following code segment was modified for release 5.0.019.  !!           !(5.0.019 - LR)
      ! --- update flooding, ponding, and surcharge statistics
      IF (NOde(J)%datatype/=E_OUTFALL) THEN
         IF (newvolume > NOde(J)%fullvolume .OR. NOde(J)%overflow > 0.0) THEN
            NOdestats(J)%timeflooded = NOdestats(J)%timeflooded + Tstep
            NOdestats(J)%volflooded = NOdestats(J)%volflooded + NOde(J)%overflow * Tstep
            IF (canpond) NOdestats(J)%maxpondedvol = max(NOdestats(J)%maxpondedvol, &
                  & (newvolume - NOde(J)%fullvolume))
         END IF
         IF (newdepth + NOde(J)%invertelev + FUDGE >= NOde(J)%crownelev) NOdestats(J) &
               & %timesurcharged = NOdestats(J)%timesurcharged + Tstep !(5.0.022 - LR)
      END IF
      !!  End of modified code segment.  !!                                      !(5.0.019 - LR)

      ! --- update storage statistics
      IF (NOde(J)%datatype == E_STORAGE) THEN
         k = NOde(J)%subindex
         SToragestats(k)%avgvol = SToragestats(k)%avgvol + newvolume
         SToragestats(k)%losses = SToragestats(k)%losses + STorage(NOde(J)%subindex)%losses !(5.0.018-LR)
         newvolume = min(newvolume, NOde(J)%fullvolume) !(5.0.019 - LR)
         IF (newvolume > SToragestats(k)%maxvol) THEN
            SToragestats(k)%maxvol = newvolume
            SToragestats(k)%maxvoldate = Adate
         END IF
         SToragestats(k)%maxflow = max(SToragestats(k)%maxflow, NOde(J)%outflow)
      END IF

      ! --- update outfall statistics
      IF (NOde(J)%datatype == E_OUTFALL .AND. NOde(J)%inflow >= MIN_RUNOFF_FLOW) THEN
         k = NOde(J)%subindex
         OUtfallstats(k)%avgflow = OUtfallstats(k)%avgflow + NOde(J)%inflow
         OUtfallstats(k)%maxflow = max(OUtfallstats(k)%maxflow, NOde(J)%inflow)
         OUtfallstats(k)%totalperiods = INT(OUtfallstats(k)%totalperiods + 1, KIND=KIND(&
               OUtfallstats(k)%totalperiods))
         DO p = 1, NObjects(E_POLLUT)
            OUtfallstats(k)%totalload(p) = OUtfallstats(k)%totalload(p) + NOde(J)%inflow * NOde(J) &
                  & %newqual(p) * LPERFT3 * Tstep * POllut(p)%mcf
         END DO
         SYsoutfallflow = SYsoutfallflow + NOde(J)%inflow
      END IF

      ! --- update inflow statistics                                            !(5.0.019 - LR)
      ! !(5.0.012 - LR)
      NOdestats(J)%totlatflow = NOdestats(J)%totlatflow + ( &
            (NOde(J)%oldlatflow + NOde(J)%newlatflow) &
            & * 0.5 * Tstep)
      !(5.0.012 - LR)

      NOdestats(J)%maxlatflow = max(NOde(J)%newlatflow, NOdestats(J)%maxlatflow)
      IF (NOde(J)%inflow > NOdestats(J)%maxinflow) THEN
         NOdestats(J)%maxinflow = NOde(J)%inflow
         NOdestats(J)%maxinflowdate = Adate
      END IF

      ! --- update overflow statistics                                          !(5.0.019 - LR)
      IF (NOde(J)%overflow > NOdestats(J)%maxoverflow) THEN
         NOdestats(J)%maxoverflow = NOde(J)%overflow
         NOdestats(J)%maxoverflowdate = Adate
      END IF
   END SUBROUTINE stats_updatenodestats


   !
   !=============================================================================

   SUBROUTINE stats_updatelinkstats(J, Tstep, Adate)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   j = link index
      !           tStep = routing time step (sec)
      !           aDate = current date/time
      !  Output:  none
      !  Purpose: updates flow statistics for a link.
      !
      USE headers
      USE modlink
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: J
      REAL(KIND=REAL64), INTENT(IN) :: Tstep
      REAL(KIND=REAL64), INTENT(IN) :: Adate
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: dq, q, v
      INTEGER :: k
      !
      ! End of declarations
      !

      ! --- update max. flow
      !(5.0.010 - LR)
      dq = ARrlink(J)%newflow - ARrlink(J)%oldflow !(5.0.010 - LR)
      q = abs(ARrlink(J)%newflow)
      IF (q > LInkstats(J)%maxflow) THEN
         LInkstats(J)%maxflow = q
         LInkstats(J)%maxflowdate = Adate
      END IF

      ! --- update max. velocity
      v = link_getvelocity(J, q, ARrlink(J)%newdepth)
      IF (v > LInkstats(J)%maxveloc) THEN
         LInkstats(J)%maxveloc = v
         LInkstats(J)%maxvelocdate = Adate
      END IF

      ! --- update max. depth
      IF (ARrlink(J)%newdepth > LInkstats(J)%maxdepth) LInkstats(J)%maxdepth = ARrlink(J)%newdepth

      IF (ARrlink(J)%datatype == E_PUMP) THEN
         IF (q >= ARrlink(J)%qfull) LInkstats(J)%timefullflow = LInkstats(J)%timefullflow + Tstep
         !(5.0.012 - LR)
         IF (q > MIN_RUNOFF_FLOW) THEN !(5.0.012 - LR)
            k = ARrlink(J)%subindex !(5.0.012 - LR)
            PUmpstats(k)%minflow = min(PUmpstats(k)%minflow, q) !(5.0.022 - LR)
            PUmpstats(k)%maxflow = LInkstats(J)%maxflow !(5.0.012 - LR)
            PUmpstats(k)%avgflow = PUmpstats(k)%avgflow + q !(5.0.012 - LR)
            PUmpstats(k)%VOLUME = PUmpstats(k)%VOLUME + q * Tstep !(5.0.012 - LR)
            PUmpstats(k)%utilized = PUmpstats(k)%utilized + Tstep !(5.0.012 - LR)
            PUmpstats(k)%energy = PUmpstats(k)%energy + link_getpower(J) * Tstep / 3600.0 !(5.0.012 - LR)
            !(5.0.022 - LR)
            IF (ARrlink(J)%flowclass == DN_DRY) PUmpstats(k)%offcurvelow = PUmpstats(k) &
                  & %offcurvelow + Tstep !(5.0.022 - LR)
            !(5.0.022 - LR)
            IF (ARrlink(J)%flowclass == UP_DRY) PUmpstats(k)%offcurvehigh = PUmpstats(k) &
                  & %offcurvehigh + Tstep !(5.0.022 - LR)
            !(5.0.022 - LR)
            IF (ARrlink(J)%oldflow < MIN_RUNOFF_FLOW) PUmpstats(k)%startups = INT(PUmpstats(k) &
                  & %startups + 1, KIND=KIND(PUmpstats(k)%startups))!(5.0.022 - LR)
            PUmpstats(k)%totalperiods = INT(PUmpstats(k)%totalperiods + 1, KIND=KIND(PUmpstats(k)%&
                  totalperiods))!(5.0.012 - LR)
            LInkstats(J)%timesurcharged = LInkstats(J)%timesurcharged + Tstep !(5.0.012 - LR)
            LInkstats(J)%timefullupstream = LInkstats(J)%timefullupstream + Tstep !(5.0.012 - LR)
            LInkstats(J)%timefulldnstream = LInkstats(J)%timefulldnstream + Tstep !(5.0.012 - LR)
         END IF !(5.0.012 - LR)
      ELSE IF (ARrlink(J)%datatype == E_CONDUIT) THEN
         ! --- update sums used to compute avg. Fr and flow change
         LInkstats(J)%avgfroude = LInkstats(J)%avgfroude + ARrlink(J)%FROUDE
         LInkstats(J)%avgflowchange = LInkstats(J)%avgflowchange + abs(dq)

         ! --- update flow classification distribution
         k = ARrlink(J)%flowclass
         IF (k >= 1 .AND. k <= MAX_FLOW_CLASSES) LInkstats(J)%timeinflowclass(k) = LInkstats(J) &
               & %timeinflowclass(k) + 1

         ! --- update time conduit is full
         k = ARrlink(J)%subindex
         IF (q >= ARrlink(J)%qfull) LInkstats(J)%timefullflow = LInkstats(J)%timefullflow + Tstep
         !(5.0.012 - LR) )
         IF (COnduit(k)%capacitylimited) LInkstats(J)%timecapacitylimited = LInkstats(J) &
               & %timecapacitylimited + Tstep
         !(5.0.012 - LR)
         IF (ARrlink(J)%newdepth >= ARrlink(J)%xsect%yfull) THEN !(5.0.012 - LR)
            LInkstats(J)%timesurcharged = LInkstats(J)%timesurcharged + Tstep
            LInkstats(J)%timefullupstream = LInkstats(J)%timefullupstream + Tstep !(5.0.012 - LR)
            LInkstats(J)%timefulldnstream = LInkstats(J)%timefulldnstream + Tstep !(5.0.012 - LR)
         ELSE IF (COnduit(k)%a1 >= ARrlink(J)%xsect%afull) THEN !(5.0.012 - LR)
            LInkstats(J)%timefullupstream = LInkstats(J)%timefullupstream + Tstep !(5.0.012 - LR)
         ELSE IF (COnduit(k)%a2 >= ARrlink(J)%xsect%afull) THEN !(5.0.012 - LR)
            LInkstats(J)%timefulldnstream = LInkstats(J)%timefulldnstream + Tstep !(5.0.012 - LR)
         END IF
      END IF

      ! --- update flow turn count                                              !(5.0.010 - LR)
      k = LInkstats(J)%flowturnsign !(5.0.010 - LR)
      LInkstats(J)%flowturnsign = INT(sgn(dq), KIND=KIND(LInkstats(J)%flowturnsign))!(5.0.010 - LR)
      IF (abs(dq) > 0.001 .AND. k * LInkstats(J)%flowturnsign < 0) LInkstats(J) &
            & %flowturns = LInkstats(J)%flowturns + 1
      !(5.0.010 - LR)
   END SUBROUTINE stats_updatelinkstats
   !
   !!=============================================================================
   !
   !void  stats_findMaxStats()
   !!
   !!  Input:   none
   !!  Output:  none
   !!  Purpose: finds nodes & links with highest mass balance errors
   !!           & highest times Courant time-step critical.
   !!
   !{
   !    int    j
   !    double x
   !
   !    ! --- initialize max. stats arrays
   !    for (j=0 j<MAX_STATS j++)
   !    {
   !        MaxMassBalErrs(j).objType = E_NODE
   !        MaxMassBalErrs(j).index   = -1
   !        MaxMassBalErrs(j).value   = -1.0                                      !(5.0.010 - LR)
   !        MaxCourantCrit(j).index   = -1
   !        MaxCourantCrit(j).value   = -1.0                                      !(5.0.010 - LR)
   !        MaxFlowTurns(j).index     = -1                                        !(5.0.010 - LR)
   !        MaxFlowTurns(j).value     = -1.0                                      !(5.0.010 - LR)
   !    }
   !
   !    ! --- find links with most flow turns                                     !(5.0.010 - LR)
   !    if ( StepCount > 2 )                                                       !(5.0.010 - LR)
   !    {                                                                          !(5.0.010 - LR)
   !        for (j=0 j<Nobjects(LINK) j++)                                       !(5.0.010 - LR)
   !        {                                                                      !(5.0.010 - LR)
   !            x = 100.0 * LinkStats(j).flowTurns / (2./3.*(StepCount-2))        !(5.0.010 - LR)
   !            stats_updateMaxStats(MaxFlowTurns, LINK, j, x)                    !(5.0.010 - LR)
   !        }                                                                      !(5.0.010 - LR)
   !    }                                                                          !(5.0.010 - LR)
   !
   !    ! --- find nodes with largest mass balance errors
   !    for (j=0 j<Nobjects(E_NODE) j++)
   !    {
   !        ! --- skip terminal nodes and nodes with negligible inflow
   !        if ( Node(j).degree <= 0  ) continue
   !        if ( NodeInflow(j) <= 0.1 ) continue
   !
   !        ! --- evaluate mass balance error
   !        !     (Note: NodeInflow & NodeOutflow include any initial and final   !(5.0.018 - LR)
   !        !            stored volumes, respectively).                           !(5.0.018 - LR)
   !        if ( NodeInflow(j)  > 0.0 )
   !            x = 1.0 - NodeOutflow(j) / NodeInflow(j)                          !(5.0.018 - LR)
   !        else if ( NodeOutflow(j) > 0.0 ) x = -1.0
   !        else                             x = 0.0
   !        stats_updateMaxStats(MaxMassBalErrs, E_NODE, j, 100.0*x)
   !    }
   !
   !    ! --- stop if not using a variable time step
   !    if ( RouteModel != DW .or. CourantFactor == 0.0 ) return
   !
   !    ! --- find nodes most frequently Courant critical
   !    for (j=0 j<Nobjects(E_NODE) j++)
   !    {
   !        x = NodeStats(j).timeCourantCritical / StepCount
   !        stats_updateMaxStats(MaxCourantCrit, E_NODE, j, 100.0*x)
   !    }
   !
   !    ! --- find links most frequently Courant critical
   !    for (j=0 j<Nobjects(LINK) j++)
   !    {
   !        x = LinkStats(j).timeCourantCritical / StepCount
   !        stats_updateMaxStats(MaxCourantCrit, LINK, j, 100.0*x)
   !    }
   !}
   !
   !!=============================================================================
   !
   !void  stats_updateMaxStats(TMaxStats maxStats(), int i, int j, double x)
   !!
   !!  Input:   maxStats() = array of critical statistics values
   !!           i = object category (E_NODE or LINK)
   !!           j = object index
   !!           x = value of statistic for the object
   !!  Output:  none
   !!  Purpose: updates the collection of most critical statistics
   !!
   !{
   !    int   k
   !    TMaxStats maxStats1, maxStats2
   !    maxStats1.objType = i
   !    maxStats1.index   = j
   !    maxStats1.value   = x
   !    for (k=0 k<MAX_STATS k++)
   !    {
   !        if ( fabs(maxStats1.value) > fabs(maxStats(k).value) )
   !        {
   !            maxStats2 = maxStats(k)
   !            maxStats(k) = maxStats1
   !            maxStats1 = maxStats2
   !        }
   !    }
   !}
   !
   !!=============================================================================
END MODULE modstats
