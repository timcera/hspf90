MODULE modmassbal
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE headers
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   REAL(KIND=REAL64), PARAMETER :: MAX_RUNOFF_BALANCE_ERR = 10.0, MAX_FLOW_BALANCE_ERR = 10.0
   !
   ! Local variable declarations
   !
   TYPE(troutingtotals) :: flowtotals, oldstepflowtotals, stepflowtotals
   TYPE(tgwatertotals) :: gwatertotals
   TYPE(tloadingtotals), ALLOCATABLE, DIMENSION(:) :: loadingtotals
   REAL(KIND=REAL64), ALLOCATABLE, DIMENSION(:) :: nodeinflow, nodeoutflow
   TYPE(troutingtotals), ALLOCATABLE, DIMENSION(:) :: qualtotals, stepqualtotals
   TYPE(trunofftotals) :: runofftotals
   REAL(KIND=REAL64) :: totalarea
   !
   ! End of declarations
   !
   !-----------------------------------------------------------------------------
   !   massbal.c
   !
   !   Project:  EPA SWMM5
   !   Version:  5.0
   !   Date:     6/19/07   (Build 5.0.010)
   !             2/4/08    (Build 5.0.012)
   !             4/10/09   (Build 5.0.015)
   !             10/7/09   (Build 5.0.017)
   !             11/18/09  (Build 5.0.018)
   !             07/30/10  (Build 5.0.019)
   !   Author:   L. Rossman
   !
   !   Mass balance functions
   !-----------------------------------------------------------------------------
   !#define _CRT_SECURE_NO_DEPRECATE
   !
   !#include <stdlib.h>
   !#include <math.h>
   !#include "headers.h"
   !-----------------------------------------------------------------------------
   !  Constants
   !-----------------------------------------------------------------------------

   !-----------------------------------------------------------------------------
   !  Shared variables
   !-----------------------------------------------------------------------------
   !kind= 1
   ! overall surface runoff continuity totals
   ! overall WQ washoff continuity totals
   ! overall groundwater continuity totals
   ! overall routed flow continuity totals
   ! overall routed WQ continuity totals
   ! routed flow totals over time step

   !-----------------------------------------------------------------------------
   !  Exportable variables
   !-----------------------------------------------------------------------------
   ! routed WQ totals over time step
   ! total inflow volume to each node (ft3)
   ! total outflow volume from each node (ft3)

   !-----------------------------------------------------------------------------
   !  External functions (declared in funcs.h)
   !-----------------------------------------------------------------------------
   !  massbal_open                (called from swmm_start in swmm5.c)
   !  massbal_close               (called from swmm_end in swmm5.c)
   !  massbal_report              (called from swmm_end in swmm5.c)
   !  massbal_updateRunoffTotals  (called from subcatch_getRunoff)
   !  massbal_updateLoadingTotals (called from subcatch_getBuildup)              !(5.0.019 - LR)
   !  massbal_updateGwaterTotals  (called from updateMassBal in gwater.c)
   !  massbal_updateRoutingTotals (called from routing_execute)
   !  massbal_initTimeStepTotals  (called from routing_execute)
   !  massbal_addInflowFlow       (called from routing.c)
   !  massbal_addInflowQual       (called from routing.c)
   !  massbal_addOutflowFlow      (called from removeOutflows in routing.c)
   !  massbal_addOutflowQual      (called from removeOutflows in routing.c)
   !  massbal_addNodeLosses       (called from findEvap in routing.c)            !(5.0.015 - LR)
   !  massbal_addReactedMass      (called from qualrout.c & treatmnt.c)
   !  massbal_getStepFlowError    (called from routing.c)                        !(5.0.012 - LR)

   !-----------------------------------------------------------------------------
   !  Local Functions
   !-----------------------------------------------------------------------------
   !double massbal_getBuildup(int pollut)
   !double massbal_getStorage(char isFinalStorage)
   !double massbal_getStoredMass(int pollut)                                      !(5.0.019 - LR)
   !double massbal_getRunoffError(void)
   !double massbal_getLoadingError(void)
   !double massbal_getGwaterError(void)
   !double massbal_getFlowError(void)
   !double massbal_getQualError(void)

CONTAINS ! total drainage area (ft2)
   !=============================================================================

   FUNCTION massbal_open()
      !
      !  Input:   none
      !  Output:  returns error code
      !  Purpose: opens and initializes mass balance continuity checking.
      !
      USE headers
      USE report
      INTEGER :: massbal_open
      !
      ! Local variable declarations
      !
      INTEGER :: j, lstat1, lstat2, n
      !
      ! End of declarations
      !

      !real(kind=dp) :: gwater_getVolume, snow_getSnowCover, subcatch_getStorage

      ! --- initialize global continuity errors
      RUnofferror = 0.0
      GWatererror = 0.0
      FLowerror = 0.0
      QUalerror = 0.0

      ! --- initialize runoff totals
      RUnofftotals%RAINFALL = 0.0
      RUnofftotals%EVap = 0.0
      RUnofftotals%infil = 0.0
      RUnofftotals%runoff = 0.0
      RUnofftotals%snowremoved = 0.0
      RUnofftotals%initstorage = 0.0
      RUnofftotals%initsnowcover = 0.0
      TOtalarea = 0.0
      DO j = 1, NObjects(E_SUBCATCH)
         !RunoffTotals%initStorage = RunoffTotals%initStorage + subcatch_getStorage(j)     !(5.0.019
         !- LR)
         !RunoffTotals%initSnowCover = RunoffTotals%initSnowCover + snow_getSnowCover(j)
         TOtalarea = TOtalarea + SUbcatch(j)%area
      END DO

      ! --- initialize groundwater totals
      GWatertotals%infil = 0.0
      GWatertotals%upperevap = 0.0
      GWatertotals%lowerevap = 0.0
      GWatertotals%lowerperc = 0.0
      GWatertotals%gwater = 0.0
      GWatertotals%initstorage = 0.0
      GWatertotals%finalstorage = 0.0
      DO j = 1, NObjects(E_SUBCATCH)
         !GwaterTotals%initStorage = GwaterTotals%initStorage + gwater_getVolume(j) *
         !Subcatch(j)%area
      END DO

      ! --- initialize node flow & storage totals
      FLowtotals%dwinflow = 0.0
      FLowtotals%wwinflow = 0.0
      FLowtotals%gwinflow = 0.0
      FLowtotals%iiinflow = 0.0
      FLowtotals%exinflow = 0.0
      FLowtotals%flooding = 0.0
      FLowtotals%outflow = 0.0
      FLowtotals%reacted = 0.0
      FLowtotals%initstorage = 0.0
      DO j = 1, NObjects(E_NODE)
         FLowtotals%initstorage = FLowtotals%initstorage + NOde(j)%newvolume
      END DO
      DO j = 1, NObjects(LINK)
         FLowtotals%initstorage = FLowtotals%initstorage + ARrlink(j)%newvolume
      END DO
      STepflowtotals = FLowtotals

      ! --- initialize arrays to null
      IF (allocated(LOadingtotals)) DEALLOCATE(LOadingtotals)
      IF (allocated(QUaltotals)) DEALLOCATE(QUaltotals)
      IF (allocated(STepqualtotals)) DEALLOCATE(STepqualtotals)
      IF (allocated(NOdeinflow)) DEALLOCATE(NOdeinflow)
      IF (allocated(NOdeoutflow)) DEALLOCATE(NOdeoutflow)

      ! --- allocate memory for WQ washoff continuity totals
      n = NObjects(E_POLLUT)
      IF (n > 0) THEN
         ALLOCATE(LOadingtotals(n), stat=lstat1)
         IF (lstat1/=0) THEN
            CALL report_writeerrormsg(ERR_MEMORY, "")
            massbal_open = ERrorcode
            RETURN
         END IF
         DO j = 1, n
            LOadingtotals(j)%initload = massbal_getbuildup(j)
            LOadingtotals(j)%buildup = 0.0
            LOadingtotals(j)%deposition = 0.0
            LOadingtotals(j)%sweeping = 0.0
            LOadingtotals(j)%infil = 0.0
            LOadingtotals(j)%bmpremoval = 0.0
            LOadingtotals(j)%runoff = 0.0
            LOadingtotals(j)%finalload = 0.0
         END DO
      END IF

      ! --- allocate memory for nodal WQ continuity totals
      IF (n > 0) THEN
         ALLOCATE(QUaltotals(n), stat=lstat1)
         ALLOCATE(STepqualtotals(n), stat=lstat2)
         IF (lstat1/=0 .OR. lstat2/=0) THEN
            CALL report_writeerrormsg(ERR_MEMORY, "")
            massbal_open = ERrorcode
            RETURN
         END IF
      END IF

      ! --- initialize WQ totals
      DO j = 1, n
         QUaltotals(j)%dwinflow = 0.0
         QUaltotals(j)%wwinflow = 0.0
         QUaltotals(j)%gwinflow = 0.0
         QUaltotals(j)%exinflow = 0.0
         QUaltotals(j)%flooding = 0.0
         QUaltotals(j)%outflow = 0.0
         QUaltotals(j)%reacted = 0.0
         QUaltotals(j)%initstorage = massbal_getstoredmass(j) !(5.0.019 - LR)
      END DO

      ! --- initialize totals used over a single time step
      CALL massbal_inittimesteptotals()

      ! --- allocate memory for nodal flow continuity
      IF (NObjects(E_NODE) > 0) THEN
         ALLOCATE(NOdeinflow(NObjects(E_NODE)), stat=lstat1)
         IF (lstat1/=0) THEN
            CALL report_writeerrormsg(ERR_MEMORY, "")
            massbal_open = ERrorcode
            RETURN
         END IF
         ALLOCATE(NOdeoutflow(NObjects(E_NODE)), stat=lstat2)
         IF (lstat2/=0) THEN
            CALL report_writeerrormsg(ERR_MEMORY, "")
            massbal_open = ERrorcode
            RETURN
         END IF
         DO j = 1, NObjects(E_NODE)
            NOdeinflow(j) = NOde(j)%newvolume
         END DO
      END IF
      massbal_open = ERrorcode
   END FUNCTION massbal_open


   !=============================================================================

   SUBROUTINE massbal_close()
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: frees memory used by mass balance system.
      !
      DEALLOCATE(LOadingtotals)
      DEALLOCATE(QUaltotals)
      DEALLOCATE(STepqualtotals)
      DEALLOCATE(NOdeinflow)
      DEALLOCATE(NOdeoutflow)
   END SUBROUTINE massbal_close


   !!=============================================================================
   !
   SUBROUTINE massbal_report()
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: reports mass balance results.
      !
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: gwarea
      !
      ! End of declarations
      !
      gwarea = 0.0

      !    if ( Nobjects(E_SUBCATCH) > 0 ) then
      !        if ( massbal_getRunoffError() > MAX_RUNOFF_BALANCE_ERR .or. &
      !            &RptFlags%continuity) call report_writeRunoffError(RunoffTotals, TotalArea)
      !
      !        if ( Nobjects(E_POLLUT) > 0 .and. .not. IgnoreQuality ) then
      ! !(5.0.018 - LR)
      !            if ( massbal_getLoadingError() > MAX_RUNOFF_BALANCE_ERR .or. &
      !                &RptFlags%continuity) call report_writeLoadingError(LoadingTotals)
      !        end if
      !    end if
      !
      !    if ( Nobjects(E_AQUIFER) > 0  .and. .not. IgnoreGwater ) then
      ! !(5.0.018 - LR)
      !        if ( massbal_getGwaterError() > MAX_RUNOFF_BALANCE_ERR .or. &
      !            &RptFlags%continuity) then
      !            do j =1, Nobjects(E_SUBCATCH)
      !                if ( Subcatch(j)%groundwater ) gwArea =gwArea + Subcatch(j)%area
      !            end do
      !            if ( gwArea > 0.0 ) call report_writeGwaterError(GwaterTotals, gwArea)
      !        end if
      !    end if

      !    if ( Nobjects(E_NODE) > 0 .and. .not. IgnoreRouting ) then
      ! !(5.0.018 - LR)
      !        if ( massbal_getFlowError() > MAX_FLOW_BALANCE_ERR .or. &
      !            &RptFlags%continuity) call report_writeFlowError(FlowTotals)
      !
      !        if ( Nobjects(E_POLLUT) > 0 .and. .not. IgnoreQuality ) then
      ! !(5.0.018 - LR)
      !            if ( massbal_getQualError() > MAX_FLOW_BALANCE_ERR .or. &
      !                &RptFlags%continuity) call report_writeQualError(QualTotals)
      !        end if
      !    end if
   END SUBROUTINE massbal_report


   !
   !=============================================================================

   FUNCTION massbal_getbuildup(P)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   p = pollutant index
      !  Output:  returns total pollutant buildup (lbs or kg)
      !  Purpose: computes current total buildup of a pollutant over study area.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: massbal_getbuildup
      INTEGER, INTENT(IN) :: P
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: load
      !
      ! End of declarations
      !

      load = 0.0
      !    for (j=0 j<Nobjects(SUBCATCH) j++)
      !    {
      !        for (i = 0 i < Nobjects(LANDUSE) i++)
      !        {
      !            load += Subcatch(j).landFactor(i).buildup(p)
      !        }
      !        load += Subcatch(j).pondedQual(p) * subcatch_getDepth(j) *
      !                    Subcatch(j).area * Pollut(p).mcf
      !    }
      massbal_getbuildup = REAL(load, KIND=KIND(massbal_getbuildup))
   END FUNCTION massbal_getbuildup


   !
   !!=============================================================================
   !
   !void massbal_updateRunoffTotals(double vRainfall, double vEvap, double vInfil,
   !                                double vRunoff)
   !!
   !!  Input:   vRain   = rainfall volume (ft3)
   !!           vEvap   = evaporation volume (ft3)
   !!           vInfil  = infiltration volume (ft3)
   !!           vRunoff = runoff volume (ft3)
   !!  Output:  none
   !!  Purpose: updates runoff totals after current time step.
   !!
   !{
   !    RunoffTotals.rainfall += vRainfall
   !    RunoffTotals.evap     += vEvap
   !    RunoffTotals.infil    += vInfil
   !    RunoffTotals.runoff   += vRunoff
   !}
   !
   !!=============================================================================
   !
   !void massbal_updateGwaterTotals(double vInfil, double vUpperEvap, double vLowerEvap,
   !                                double vLowerPerc, double vGwater)
   !!
   !!  Input:   vInfil = volume depth of infiltrated water (ft)
   !!           vUpperEvap = volume depth of upper evaporation (ft)
   !!           vLowerEvap = volume depth of lower evaporation (ft)
   !!           vLowerPerc = volume depth of percolation to deep GW (ft)
   !!           vGwater = volume depth of groundwater outflow (ft)
   !!  Output:  none
   !!  Purpose: updates groundwater totals after current time step.
   !!
   !{
   !    GwaterTotals.infil     += vInfil
   !    GwaterTotals.upperEvap += vUpperEvap
   !    GwaterTotals.lowerEvap += vLowerEvap
   !    GwaterTotals.lowerPerc += vLowerPerc
   !    GwaterTotals.gwater    += vGwater
   !}
   !
   !=============================================================================

   SUBROUTINE massbal_inittimesteptotals()
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: initializes routing totals for current time step.
      !
      USE headers
      !
      ! Local variable declarations
      !
      INTEGER :: j
      !
      ! End of declarations
      !

      OLdstepflowtotals = STepflowtotals
      STepflowtotals%dwinflow = 0.0
      STepflowtotals%wwinflow = 0.0
      STepflowtotals%gwinflow = 0.0
      STepflowtotals%iiinflow = 0.0
      STepflowtotals%exinflow = 0.0
      STepflowtotals%flooding = 0.0
      STepflowtotals%outflow = 0.0
      STepflowtotals%reacted = 0.0
      DO j = 1, NObjects(E_POLLUT)
         STepqualtotals(j)%dwinflow = 0.0
         STepqualtotals(j)%wwinflow = 0.0
         STepqualtotals(j)%gwinflow = 0.0
         STepqualtotals(j)%iiinflow = 0.0
         STepqualtotals(j)%exinflow = 0.0
         STepqualtotals(j)%flooding = 0.0
         STepqualtotals(j)%outflow = 0.0
         STepqualtotals(j)%reacted = 0.0
      END DO
   END SUBROUTINE massbal_inittimesteptotals


   !
   !=============================================================================

   SUBROUTINE massbal_addinflowflow(Atype, Q)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT8, &
            REAL64
      !
      !  Input:   type = type of inflow
      !           q    = inflow rate (cfs)
      !  Output:  none
      !  Purpose: adds flow inflow to routing totals for current time step.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER(KIND=INT8), INTENT(IN) :: Atype
      REAL(KIND=REAL64), INTENT(IN) :: Q
      !
      ! End of declarations
      !
      SELECT CASE (Atype)
      CASE (DRY_WEATHER_INFLOW)
         STepflowtotals%dwinflow = STepflowtotals%dwinflow + Q
      CASE (WET_WEATHER_INFLOW)
         STepflowtotals%wwinflow = STepflowtotals%wwinflow + Q
      CASE (GROUNDWATER_INFLOW)
         STepflowtotals%gwinflow = STepflowtotals%gwinflow + Q
      CASE (RDII_INFLOW)
         STepflowtotals%iiinflow = STepflowtotals%iiinflow + Q
      CASE (EXTERNAL_INFLOW)
         STepflowtotals%exinflow = STepflowtotals%exinflow + Q
      END SELECT
   END SUBROUTINE massbal_addinflowflow


   !
   !!=============================================================================
   !
   !void massbal_updateLoadingTotals(int type, int p, double w)
   !!
   !!  Input:   type = type of inflow
   !!           p    = pollutant index
   !!           w    = mass loading
   !!  Output:  none
   !!  Purpose: adds inflow mass loading to loading totals for current time step.
   !!
   !{
   !    switch (type)
   !    {
   !      case BUILDUP_LOAD:     LoadingTotals(p).buildup    += w break
   !      case DEPOSITION_LOAD:  LoadingTotals(p).deposition += w break
   !      case SWEEPING_LOAD:    LoadingTotals(p).sweeping   += w break
   !      case INFIL_LOAD:       LoadingTotals(p).infil      += w break
   !      case BMP_REMOVAL_LOAD: LoadingTotals(p).bmpRemoval += w break
   !      case RUNOFF_LOAD:      LoadingTotals(p).runoff     += w break
   !    }
   !}
   !
   !=============================================================================

   SUBROUTINE massbal_addinflowqual(Atype, P, W)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT8, &
            REAL64
      !
      !  Input:   type = type of inflow
      !           p    = pollutant index
      !           w    = mass flow rate (mass/sec)
      !  Output:  none
      !  Purpose: adds quality inflow to routing totals for current time step.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER(KIND=INT8), INTENT(IN) :: Atype
      INTEGER, INTENT(IN) :: P
      REAL(KIND=REAL64), INTENT(IN) :: W
      !
      ! End of declarations
      !

      IF (P < 0 .OR. P > NObjects(E_POLLUT)) RETURN
      SELECT CASE (Atype)
      CASE (DRY_WEATHER_INFLOW)
         STepqualtotals(P)%dwinflow = STepqualtotals(P)%dwinflow + W
      CASE (WET_WEATHER_INFLOW)
         STepqualtotals(P)%wwinflow = STepqualtotals(P)%wwinflow + W
      CASE (GROUNDWATER_INFLOW)
         STepqualtotals(P)%gwinflow = STepqualtotals(P)%gwinflow + W
      CASE (EXTERNAL_INFLOW)
         STepqualtotals(P)%exinflow = STepqualtotals(P)%exinflow + W
      CASE (RDII_INFLOW)
         STepqualtotals(P)%iiinflow = STepqualtotals(P)%iiinflow + W
      END SELECT
   END SUBROUTINE massbal_addinflowqual


   !
   !!=============================================================================
   !
   SUBROUTINE massbal_addoutflowflow(Q, Isflooded)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   q = outflow flow rate (cfs)
      !           isFlooded = TRUE if outflow represents internal flooding
      !  Output:  none
      !  Purpose: adds flow outflow over current time step to routing totals.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Q
      INTEGER, INTENT(IN) :: Isflooded
      !
      ! End of declarations
      !

      IF (Q < 0.0) THEN
         STepflowtotals%exinflow = STepflowtotals%exinflow - Q
      ELSE IF (Isflooded > 0) THEN
         STepflowtotals%flooding = STepflowtotals%flooding + Q
      ELSE
         STepflowtotals%outflow = STepflowtotals%outflow + Q
      END IF
   END SUBROUTINE massbal_addoutflowflow


   !
   !!=============================================================================
   !
   SUBROUTINE massbal_addoutflowqual(P, W, Isflooded)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   p = pollutant index
      !           w = mass outflow rate (mass/sec)
      !           isFlooded = TRUE if outflow represents internal flooding
      !  Output:  none
      !  Purpose: adds pollutant outflow over current time step to routing totals.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: P
      REAL(KIND=REAL64), INTENT(IN) :: W
      INTEGER, INTENT(IN) :: Isflooded
      !
      ! End of declarations
      !

      IF (P < 1 .OR. P > NObjects(E_POLLUT)) RETURN
      IF (W < 0.0) THEN
         STepqualtotals(P)%exinflow = STepqualtotals(P)%exinflow - W
      ELSE IF (Isflooded > 0) THEN
         STepqualtotals(P)%flooding = STepqualtotals(P)%flooding + W
      ELSE
         STepqualtotals(P)%outflow = STepqualtotals(P)%outflow + W
      END IF
   END SUBROUTINE massbal_addoutflowqual


   !
   !!=============================================================================
   !
   SUBROUTINE massbal_addreactedmass(P, W)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   p = pollutant index
      !           w = rate of mass reacted (mass/sec)
      !  Output:  none
      !  Purpose: adds mass reacted during current time step to routing totals.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      INTEGER, INTENT(IN) :: P
      REAL(KIND=REAL64), INTENT(IN) :: W
      !
      ! End of declarations
      !
      IF (P < 1 .OR. P > NObjects(E_POLLUT)) RETURN
      STepqualtotals(P)%reacted = STepqualtotals(P)%reacted + W
   END SUBROUTINE massbal_addreactedmass


   !
   !!=============================================================================
   !
   SUBROUTINE massbal_addnodelosses(Losses) !(5.0.015 - LR)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   losses = evaporation + infiltration loss from all nodes (ft3)     !(5.0.015 - LR)
      !  Output:  none
      !  Purpose: adds node losses over current time step to routing totals.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Losses
      !
      ! End of declarations
      !
      STepflowtotals%reacted = STepflowtotals%reacted + Losses !(5.0.015 - LR)
      FLowtotals%reacted = FLowtotals%reacted + Losses !(5.0.015 - LR)
   END SUBROUTINE massbal_addnodelosses


   !=============================================================================

   SUBROUTINE massbal_updateroutingtotals(Tstep)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   tStep = time step (sec)
      !  Output:  none
      !  Purpose: updates overall routing totals with totals from current time step.
      !
      USE headers
      !
      ! Dummy argument declarations
      !
      REAL(KIND=REAL64), INTENT(IN) :: Tstep
      !
      ! Local variable declarations
      !
      INTEGER :: j
      !
      ! End of declarations
      !

      FLowtotals%dwinflow = FLowtotals%dwinflow + STepflowtotals%dwinflow * Tstep
      FLowtotals%wwinflow = FLowtotals%wwinflow + STepflowtotals%wwinflow * Tstep
      FLowtotals%gwinflow = FLowtotals%gwinflow + STepflowtotals%gwinflow * Tstep
      FLowtotals%iiinflow = FLowtotals%iiinflow + STepflowtotals%iiinflow * Tstep
      FLowtotals%exinflow = FLowtotals%exinflow + STepflowtotals%exinflow * Tstep
      FLowtotals%flooding = FLowtotals%flooding + STepflowtotals%flooding * Tstep
      FLowtotals%outflow = FLowtotals%outflow + STepflowtotals%outflow * Tstep
      DO j = 1, NObjects(E_POLLUT)
         QUaltotals(j)%dwinflow = QUaltotals(j)%dwinflow + STepqualtotals(j)%dwinflow * Tstep
         QUaltotals(j)%wwinflow = QUaltotals(j)%wwinflow + STepqualtotals(j)%wwinflow * Tstep
         QUaltotals(j)%gwinflow = QUaltotals(j)%gwinflow + STepqualtotals(j)%gwinflow * Tstep
         QUaltotals(j)%iiinflow = QUaltotals(j)%iiinflow + STepqualtotals(j)%iiinflow * Tstep
         QUaltotals(j)%exinflow = QUaltotals(j)%exinflow + STepqualtotals(j)%exinflow * Tstep
         QUaltotals(j)%flooding = QUaltotals(j)%flooding + STepqualtotals(j)%flooding * Tstep
         QUaltotals(j)%outflow = QUaltotals(j)%outflow + STepqualtotals(j)%outflow * Tstep
         QUaltotals(j)%reacted = QUaltotals(j)%reacted + STepqualtotals(j)%reacted * Tstep
      END DO

      DO j = 1, NObjects(E_NODE)
         NOdeinflow(j) = NOdeinflow(j) + NOde(j)%inflow * Tstep
         IF (NOde(j)%datatype == E_OUTFALL .OR. NOde(j)%degree == 0) THEN
            NOdeoutflow(j) = NOdeoutflow(j) + NOde(j)%inflow * Tstep
         ELSE
            NOdeoutflow(j) = NOdeoutflow(j) + NOde(j)%outflow * Tstep !(5.0.012 - LR)
            IF (NOde(j)%newvolume <= NOde(j)%fullvolume) NOdeoutflow(j) = NOdeoutflow(j) + NOde(j) &
                  & %overflow * Tstep
            !(5.0.012 - LR)
         END IF
      END DO
   END SUBROUTINE massbal_updateroutingtotals


   !
   !=============================================================================

   FUNCTION massbal_getstorage(Isfinalstorage)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   isFinalStorage = TRUE if at final time period
      !  Output:  returns storage volume used (ft3)
      !  Purpose: computes total system storage (nodes + links) filled
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: massbal_getstorage
      LOGICAL, INTENT(IN) :: Isfinalstorage
      !
      ! Local variable declarations
      !
      INTEGER :: j
      REAL(KIND=REAL64) :: nodestorage, totalstorage
      !
      ! End of declarations
      !
      totalstorage = 0.0
      ! --- get volume in nodes                                                 !(5.0.017 - LR)
      DO j = 1, NObjects(E_NODE)
         nodestorage = NOde(j)%newvolume
         IF (Isfinalstorage) NOdeoutflow(j) = NOdeoutflow(j) + nodestorage
         totalstorage = totalstorage + nodestorage
      END DO

      ! --- skip final link storage for Steady Flow routing                     !(5.0.017 - LR)
      IF (Isfinalstorage .AND. ROutemodel == SF) THEN
         massbal_getstorage = REAL(totalstorage, KIND=KIND(massbal_getstorage))!(5.0.017 - LR)
         RETURN
      END IF

      ! --- add on volume stored in links                                       !(5.0.017 - LR)
      DO j = 1, NObjects(LINK)
         totalstorage = totalstorage + ARrlink(j)%newvolume
      END DO
      massbal_getstorage = REAL(totalstorage, KIND=KIND(massbal_getstorage))
   END FUNCTION massbal_getstorage


   !
   !!=============================================================================
   !
   !void massbal_getSysFlows(double f, double sysFlows())
   !!
   !!  Input:   f = time weighting factor
   !!  Output:  sysFlows = array of total system flows
   !!  Purpose: retrieves time-weighted average of old and new system flows.
   !!
   !{
   !    double f1 = 1.0 - f
   !    sysFlows(SYS_DWFLOW) = (f1 * OldStepFlowTotals.dwInflow +
   !                             f * StepFlowTotals.dwInflow) * UCF(FLOW)
   !    sysFlows(SYS_GWFLOW) = (f1 * OldStepFlowTotals.gwInflow +
   !                             f * StepFlowTotals.gwInflow) * UCF(FLOW)
   !    sysFlows(SYS_IIFLOW) = (f1 * OldStepFlowTotals.iiInflow +
   !                             f * StepFlowTotals.iiInflow) * UCF(FLOW)
   !    sysFlows(SYS_EXFLOW) = (f1 * OldStepFlowTotals.exInflow +
   !                             f * StepFlowTotals.exInflow) * UCF(FLOW)
   !    sysFlows(SYS_FLOODING) = (f1 * OldStepFlowTotals.flooding +
   !                               f * StepFlowTotals.flooding) * UCF(FLOW)
   !    sysFlows(SYS_OUTFLOW) = (f1 * OldStepFlowTotals.outflow +
   !                              f * StepFlowTotals.outflow) * UCF(FLOW)
   !    sysFlows(SYS_STORAGE) = (f1 * OldStepFlowTotals.finalStorage +
   !                              f * StepFlowTotals.finalStorage) * UCF(VOLUME)
   !}
   !
   !!=============================================================================
   !
   !double massbal_getRunoffError()
   !!
   !!  Input:   none
   !!  Output:  none
   !!  Purpose: computes runoff mass balance error.
   !!
   !{
   !    int    j                                                                  !(5.0.019 - LR)
   !    double totalInflow
   !    double totalOutflow
   !
   !    ! --- find final storage on all subcatchments
   !    RunoffTotals.finalStorage = 0.0
   !    RunoffTotals.finalSnowCover = 0.0
   !    for (j = 0 j < Nobjects(SUBCATCH) j++)
   !    {
   !        RunoffTotals.finalStorage += subcatch_getStorage(j)                   !(5.0.019 - LR)
   !        RunoffTotals.finalSnowCover += snow_getSnowCover(j)
   !    }
   !
   !    ! --- get snow removed from system
   !    RunoffTotals.snowRemoved = Snow.removed
   !
   !    ! --- compute % difference between total inflow and outflow
   !    totalInflow  = RunoffTotals.rainfall +
   !                   RunoffTotals.initStorage +
   !                   RunoffTotals.initSnowCover
   !    totalOutflow = RunoffTotals.evap +
   !                   RunoffTotals.infil +
   !                   RunoffTotals.runoff +
   !                   RunoffTotals.snowRemoved +
   !                   RunoffTotals.finalStorage +
   !                   RunoffTotals.finalSnowCover
   !    RunoffTotals.pctError = 0.0
   !    if ( fabs(totalInflow - totalOutflow) < 1.0 )
   !    {
   !        RunoffTotals.pctError = TINY
   !    }
   !    else if ( totalInflow > 0.0 )
   !    {
   !        RunoffTotals.pctError = 100.0 * (1.0 - totalOutflow / totalInflow)
   !    }
   !    else if ( totalOutflow > 0.0 )
   !    {
   !        RunoffTotals.pctError = 100.0 * (totalInflow / totalOutflow - 1.0)
   !    }
   !    RunoffError = RunoffTotals.pctError
   !    return RunoffTotals.pctError
   !}
   !
   !!=============================================================================
   !
   !double massbal_getLoadingError()
   !!
   !!  Input:   none
   !!  Output:  none
   !!  Purpose: computes runoff load mass balance error.
   !!
   !{
   !    int    j
   !    double loadIn
   !    double loadOut
   !    double maxError = 0.0
   !
   !    for (j = 0 j < Nobjects(POLLUT) j++)
   !    {
   !        ! --- get final pollutant loading remaining on land surface
   !        LoadingTotals(j).finalLoad = massbal_getBuildup(j)
   !
   !        ! --- compute total load added to study area
   !        loadIn = LoadingTotals(j).initLoad +
   !                 LoadingTotals(j).buildup +
   !                 LoadingTotals(j).deposition
   !
   !        ! --- compute total load removed from study area
   !        loadOut = LoadingTotals(j).sweeping +
   !                  LoadingTotals(j).infil +
   !                  LoadingTotals(j).bmpRemoval +
   !                  LoadingTotals(j).runoff +
   !                  LoadingTotals(j).finalLoad
   !
   !        ! --- compute mass balance error
   !        LoadingTotals(j).pctError = 0.0
   !        if ( fabs(loadIn - loadOut) < 0.001 )
   !        {
   !            LoadingTotals(j).pctError = TINY
   !        }
   !        else if ( loadIn > 0.0 )
   !        {
   !            LoadingTotals(j).pctError = 100.0 * (1.0 - loadOut / loadIn)
   !        }
   !        else if ( loadOut > 0.0 )
   !        {
   !            LoadingTotals(j).pctError = 100.0 * (loadIn / loadOut - 1.0)
   !        }
   !        maxError = MAX(maxError, LoadingTotals(j).pctError)
   !
   !        ! --- report total counts as log10
   !        if ( Pollut(j).units == COUNT )
   !        {
   !            LoadingTotals(j).finalLoad  = LOG10(LoadingTotals(j).finalLoad)
   !            LoadingTotals(j).initLoad   = LOG10(LoadingTotals(j).initLoad)
   !            LoadingTotals(j).buildup    = LOG10(LoadingTotals(j).buildup)
   !            LoadingTotals(j).deposition = LOG10(LoadingTotals(j).deposition)
   !            LoadingTotals(j).sweeping   = LOG10(LoadingTotals(j).sweeping)
   !            LoadingTotals(j).infil      = LOG10(LoadingTotals(j).infil)
   !            LoadingTotals(j).bmpRemoval = LOG10(LoadingTotals(j).bmpRemoval)
   !            LoadingTotals(j).runoff     = LOG10(LoadingTotals(j).runoff)
   !            LoadingTotals(j).finalLoad  = LOG10(LoadingTotals(j).finalLoad)
   !        }
   !    }
   !    return maxError
   !}
   !
   !!=============================================================================
   !
   !double massbal_getGwaterError()
   !!
   !!  Input:   none
   !!  Output:  none
   !!  Purpose: computes groundwater mass balance error.
   !!
   !{
   !    int    j
   !    double totalInflow
   !    double totalOutflow
   !
   !    ! --- find final storage in groundwater
   !    GwaterTotals.finalStorage = 0.0
   !    for ( j = 0 j < Nobjects(SUBCATCH) j++ )
   !    {
   !        GwaterTotals.finalStorage += gwater_getVolume(j) * Subcatch(j).area
   !    }
   !
   !    ! --- compute % difference between total inflow and outflow
   !    totalInflow  = GwaterTotals.infil +
   !                   GwaterTotals.initStorage
   !    totalOutflow = GwaterTotals.upperEvap +
   !                   GwaterTotals.lowerEvap +
   !                   GwaterTotals.lowerPerc +
   !                   GwaterTotals.gwater +
   !                   GwaterTotals.finalStorage
   !    GwaterTotals.pctError = 0.0
   !    if ( fabs(totalInflow - totalOutflow) < 1.0 )
   !    {
   !        GwaterTotals.pctError = TINY
   !    }
   !    else if ( totalInflow > 0.0 )
   !    {
   !        GwaterTotals.pctError = 100.0 * (1.0 - totalOutflow / totalInflow)
   !    }
   !    else if ( totalOutflow > 0.0 )
   !    {
   !        GwaterTotals.pctError = 100.0 * (totalInflow / totalOutflow - 1.0)
   !    }
   !    GwaterError = GwaterTotals.pctError
   !    return GwaterTotals.pctError
   !}
   !
   !!=============================================================================
   !
   FUNCTION massbal_getflowerror()
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: computes flow routing mass balance error.
      !
      USE headers
      REAL :: massbal_getflowerror
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: totalinflow, totaloutflow
      !
      ! End of declarations
      !

      ! --- get final volume of nodes and links
      FLowtotals%finalstorage = massbal_getstorage(.TRUE.)

      ! --- compute % difference between total inflow and outflow
      totalinflow = FLowtotals%dwinflow + FLowtotals%wwinflow + FLowtotals%gwinflow + &
            & FLowtotals%iiinflow + FLowtotals%exinflow + FLowtotals%initstorage
      totaloutflow = FLowtotals%flooding + FLowtotals%outflow + FLowtotals%reacted + &
            & FLowtotals%finalstorage
      FLowtotals%pcterror = 0.0
      IF (abs(totalinflow - totaloutflow) < 1.0) THEN
         FLowtotals%pcterror = P_TINY
      ELSE IF (totalinflow > 0.0) THEN
         FLowtotals%pcterror = 100.0 * (1.0 - totaloutflow / totalinflow)
      ELSE IF (totaloutflow > 0.0) THEN
         FLowtotals%pcterror = 100.0 * (totalinflow / totaloutflow - 1.0)
      END IF
      FLowerror = FLowtotals%pcterror
      massbal_getflowerror = REAL(FLowtotals%pcterror, KIND=KIND(massbal_getflowerror))
   END FUNCTION massbal_getflowerror


   !
   !!=============================================================================
   !
   FUNCTION massbal_getqualerror()
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   none
      !  Output:  none
      !  Purpose: computes water quality routing mass balance error.
      !
      USE headers
      USE swmm5futil
      REAL :: massbal_getqualerror
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: cf, maxqualerror, totalinflow, totaloutflow
      INTEGER :: p
      !
      ! End of declarations
      !
      !double finalStorage                                                     !(5.0.019 - LR)
      maxqualerror = 0.0
      !(5.0.019 - LR)
      ! --- analyze each pollutant
      DO p = 1, NObjects(E_POLLUT)
         ! --- get final mass stored in nodes and links
         QUaltotals(p)%finalstorage = massbal_getstoredmass(p) !(5.0.019 - LR)

         ! --- compute % difference between total inflow and outflow
         totalinflow = QUaltotals(p)%dwinflow + QUaltotals(p)%wwinflow + QUaltotals(p)%gwinflow + &
               & QUaltotals(p)%iiinflow + QUaltotals(p)%exinflow + QUaltotals(p)%initstorage
         totaloutflow = QUaltotals(p)%flooding + QUaltotals(p)%outflow + QUaltotals(p)%reacted + &
               & QUaltotals(p)%finalstorage
         !(5.0.019 - LR)
         QUaltotals(p)%pcterror = 0.0
         IF (abs(totalinflow - totaloutflow) < 0.001) THEN
            QUaltotals(p)%pcterror = P_TINY
         ELSE IF (totalinflow > 0.0) THEN
            QUaltotals(p)%pcterror = 100.0 * (1.0 - totaloutflow / totalinflow)
         ELSE IF (totaloutflow > 0.0) THEN
            QUaltotals(p)%pcterror = 100.0 * (totalinflow / totaloutflow - 1.0)
         END IF

         ! --- update max. error among all pollutants
         IF (abs(QUaltotals(p)%pcterror) > abs(maxqualerror)) maxqualerror = QUaltotals(p) &
               & %pcterror

         ! --- convert totals to reporting units (lbs, kg, or Log(Count))
         cf = LPERFT3
         IF (POllut(p)%units == E_COUNT) THEN
            QUaltotals(p)%dwinflow = log10(cf * QUaltotals(p)%dwinflow)
            QUaltotals(p)%wwinflow = log10(cf * QUaltotals(p)%wwinflow)
            QUaltotals(p)%gwinflow = log10(cf * QUaltotals(p)%gwinflow)
            QUaltotals(p)%iiinflow = log10(cf * QUaltotals(p)%iiinflow)
            QUaltotals(p)%exinflow = log10(cf * QUaltotals(p)%exinflow)
            QUaltotals(p)%flooding = log10(cf * QUaltotals(p)%flooding)
            QUaltotals(p)%outflow = log10(cf * QUaltotals(p)%outflow)
            QUaltotals(p)%reacted = log10(cf * QUaltotals(p)%reacted)
            QUaltotals(p)%initstorage = log10(cf * QUaltotals(p)%initstorage)
            QUaltotals(p)%finalstorage = log10(cf * QUaltotals(p)%finalstorage)
         ELSE
            cf = cf * ucf(MASS)
            IF (POllut(p)%units == UG) cf = cf / 1000.0
            QUaltotals(p)%dwinflow = QUaltotals(p)%dwinflow * cf
            QUaltotals(p)%wwinflow = QUaltotals(p)%wwinflow * cf
            QUaltotals(p)%gwinflow = QUaltotals(p)%gwinflow * cf
            QUaltotals(p)%iiinflow = QUaltotals(p)%iiinflow * cf
            QUaltotals(p)%exinflow = QUaltotals(p)%exinflow * cf
            QUaltotals(p)%flooding = QUaltotals(p)%flooding * cf
            QUaltotals(p)%outflow = QUaltotals(p)%outflow * cf
            QUaltotals(p)%reacted = QUaltotals(p)%reacted * cf
            QUaltotals(p)%initstorage = QUaltotals(p)%initstorage * cf
            QUaltotals(p)%finalstorage = QUaltotals(p)%finalstorage * cf
         END IF
      END DO
      QUalerror = maxqualerror
      massbal_getqualerror = REAL(maxqualerror, KIND=KIND(massbal_getqualerror))
   END FUNCTION massbal_getqualerror


   !!=============================================================================
   !
   !!!  New function added.  !!                                                !(5.0.012 - LR)
   !double massbal_getStepFlowError()
   !!
   !!  Input:   none
   !!  Output:  returns fractional difference between total inflow and outflow.
   !!  Purpose: computes flow routing mass balance error at current time step.
   !!
   !{
   !    double totalInflow
   !    double totalOutflow
   !
   !    ! --- compute % difference between total inflow and outflow
   !    totalInflow  = StepFlowTotals.dwInflow +
   !                   StepFlowTotals.wwInflow +
   !                   StepFlowTotals.gwInflow +
   !                   StepFlowTotals.iiInflow +
   !                   StepFlowTotals.exInflow
   !    totalOutflow = StepFlowTotals.flooding +
   !                   StepFlowTotals.outflow +
   !                   StepFlowTotals.reacted
   !    if ( totalInflow > 0.0 )       return 1.0 - totalOutflow / totalInflow
   !    else if ( totalOutflow > 0.0 ) return totalInflow / totalOutflow - 1.0
   !    else return 0.0
   !}
   !
   !=============================================================================

   !!  New function added (as suggested by RED)  !!                           !(5.0.019 - LR)
   FUNCTION massbal_getstoredmass(P)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   p = pollutant index
      !  Output:  returns mass of pollutant.
      !  Purpose: computes mass of pollutant stored in conveyance network.
      !
      USE headers
      !
      ! Function and Dummy argument declarations
      !
      REAL :: massbal_getstoredmass
      INTEGER, INTENT(IN) :: P
      !
      ! Local variable declarations
      !
      INTEGER :: j
      REAL(KIND=REAL64) :: storedmass
      !
      ! End of declarations
      !

      storedmass = 0.0

      ! --- get mass stored in nodes
      DO j = 1, NObjects(E_NODE)
         storedmass = storedmass + NOde(j)%newvolume * NOde(j)%newqual(P)
      END DO

      ! --- get mass stored in links (except for Steady Flow routing)
      IF (ROutemodel/=SF) THEN
         DO j = 1, NObjects(LINK)
            storedmass = storedmass + ARrlink(j)%newvolume * ARrlink(j)%newqual(P)
         END DO
      END IF
      massbal_getstoredmass = REAL(storedmass, KIND=KIND(massbal_getstoredmass))
   END FUNCTION massbal_getstoredmass


   !=============================================================================

   !!  New function added.  !!                                                !(5.0.012 - LR)
   FUNCTION massbal_getstepflowerror()
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      !  Input:   none
      !  Output:  returns fractional difference between total inflow and outflow.
      !  Purpose: computes flow routing mass balance error at current time step.
      !
      USE headers
      REAL :: massbal_getstepflowerror
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: totalinflow, totaloutflow
      !
      ! End of declarations
      !

      ! --- compute % difference between total inflow and outflow
      totalinflow = STepflowtotals%dwinflow + STepflowtotals%wwinflow + STepflowtotals%gwinflow + &
            & STepflowtotals%iiinflow + STepflowtotals%exinflow
      totaloutflow = STepflowtotals%flooding + STepflowtotals%outflow + STepflowtotals%reacted
      IF (totalinflow > 0.0) THEN
         massbal_getstepflowerror = REAL(1.0 - totaloutflow / totalinflow, KIND=KIND(&
               massbal_getstepflowerror))
      ELSE IF (totaloutflow > 0.0) THEN
         massbal_getstepflowerror = REAL(totalinflow / totaloutflow - 1.0, KIND=KIND(&
               massbal_getstepflowerror))
      ELSE
         massbal_getstepflowerror = 0.0
      END IF
   END FUNCTION massbal_getstepflowerror

   !=============================================================================
END MODULE modmassbal
