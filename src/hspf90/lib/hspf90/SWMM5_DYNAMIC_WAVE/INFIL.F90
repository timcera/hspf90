MODULE infil
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: HORTON = 1, GREEN_AMPT = 2, CURVE_NUMBER = 3
   !
   ! Derived Type definitions
   !
   TYPE thorton
      REAL(KIND=REAL64) :: fmin
      REAL(KIND=REAL64) :: fmax
      REAL(KIND=REAL64) :: decay
      REAL(KIND=REAL64) :: regen
      REAL(KIND=REAL64) :: tp
      REAL(KIND=REAL64) :: f0
   END TYPE thorton
   TYPE tgrnampt
      REAL(KIND=REAL64) :: s
      REAL(KIND=REAL64) :: ks
      REAL(KIND=REAL64) :: imdmax
      REAL(KIND=REAL64) :: imd
      REAL(KIND=REAL64) :: f
      REAL(KIND=REAL64) :: t
      REAL(KIND=REAL64) :: l
      REAL(KIND=REAL64) :: fu
      REAL(KIND=REAL64) :: fumax
      LOGICAL :: sat
   END TYPE tgrnampt
   TYPE tcurvenum
      REAL(KIND=REAL64) :: smax
      REAL(KIND=REAL64) :: regen
      REAL(KIND=REAL64) :: tmax
      REAL(KIND=REAL64) :: s
      REAL(KIND=REAL64) :: fcinfil
      REAL(KIND=REAL64) :: p
      REAL(KIND=REAL64) :: t
      REAL(KIND=REAL64) :: se
      REAL(KIND=REAL64) :: fprevinfil
   END TYPE tcurvenum
   !
   ! Local variable declarations
   !
   TYPE(tcurvenum) :: cninfil
   TYPE(tgrnampt) :: gainfil
   TYPE(thorton) :: hortinfil
   !
   ! End of declarations
   !
   !-----------------------------------------------------------------------------
   !   infil.h
   !
   !   Project: EPA SWMM5
   !   Version: 5.0
   !   Date:    07/30/10   (Build 5.0.019)
   !            04/20/11   (Build 5.0.022)
   !   Author:  L. Rossman (US EPA)
   !
   !   Public interface for infiltration functions.
   !-----------------------------------------------------------------------------
   !---------------------
   ! Enumerated Constants
   !---------------------
   !enum InfilType {
   ! Horton infiltration
   ! Green-Ampt infiltration

   !---------------------
   ! Horton Infiltration
   !---------------------
   ! SCS Curve Number infiltration
   ! minimum infil. rate (ft/sec)
   ! maximum total infiltration (ft)
   ! decay coeff. of infil. rate (1/sec)
   !-----------------------------
   ! regeneration coeff. of infil. rate (1/sec)
   ! present time on infiltration curve (sec)

   !-------------------------
   ! Green-Ampt Infiltration
   !-------------------------

   ! initial infil. rate (ft/sec)
   ! avg. capillary suction (ft)
   ! saturated conductivity (ft/sec)
   !-----------------------------
   ! max. soil moisture deficit (ft/ft)
   ! current soil moisture deficit
   ! current cumulative infiltration (ft)
   ! time needed to drain upper zone (sec)
   ! depth of upper soil zone (ft)
   ! current moisture content of upper zone (ft)
   !char          Sat             ! saturation flag
   ! saturated moisture content of upper zone (ft)

   !--------------------------
   ! Curve Number Infiltration
   !--------------------------
   ! saturation flag
   ! max. infiltration capacity (ft)
   ! infil. capacity regeneration constant (1/sec)
   !-----------------------------
   ! maximum inter-event time (sec)
   ! current infiltration capacity (ft)
   ! current cumulative infiltration (ft) !F
   ! current cumulative precipitation (ft)
   ! current inter-event time (sec)
   ! current event infiltration capacity (ft)

   !-----------------------------------------------------------------------------
   !   Exported Variables
   !-----------------------------------------------------------------------------
   !extern THorton*   HortInfil
   !extern TGrnAmpt*  GAInfil
   !extern TCurveNum* CNInfil

   !!-----------------------------------------------------------------------------
   !!   Infiltration Methods
   !!-----------------------------------------------------------------------------
   !void    infil_create(int subcatchCount, int model)
   !void    infil_delete(void)
   !int     infil_readParams(int model, char* tok[], int ntoks)
   !void    infil_initState(int area, int model)
   !double  infil_getInfil(int area, int model, double tstep, double rainfall,
   !        double runon, double depth)                                           !(5.0.022 - LR)
   !
   !int     grnampt_setParams(TGrnAmpt *infil, double p[])
   !void    grnampt_initState(TGrnAmpt *infil)
   !double  grnampt_getInfil(TGrnAmpt *infil, double tstep, double irate,
   !        double depth)
   !
   !#endif

END MODULE infil ! previous infiltration rate (ft/sec) !f
