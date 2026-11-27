MODULE enums
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT8
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER(KIND=INT8), PARAMETER :: E_GAGE = 1, E_SUBCATCH = 2, E_NODE = 3, LINK = 4, E_POLLUT = 5,&
         & E_LANDUSE = 6, TIMEPATTERN = 7, E_CURVE = 8, E_TSERIES = 9, &
         & CONTROL = 10, E_TRANSECT = 11, E_AQUIFER = 12, E_UNITHYD = 13, &
         & E_SNOWMELT = 14, E_SHAPE = 15, LID = 16, MAX_OBJ_TYPES = 17, &
         & MAX_NODE_TYPES = 4, JUNCTION = 1, E_OUTFALL = 2, E_STORAGE = 3, &
         & E_DIVIDER = 4, MAX_LINK_TYPES = 5, E_CONDUIT = 1, E_PUMP = 2, &
         & E_ORIFICE = 3, E_WEIR = 4, E_OUTLET = 5, RAINFALL_FILE = 1, &
         & RUNOFF_FILE = 2, HOTSTART_FILE = 3, RDII_FILE = 4, INFLOWS_FILE = 5, &
         & OUTFLOWS_FILE = 6, NO_FILE = 1, SCRATCH_FILE = 2, USE_FILE = 3, &
         & SAVE_FILE = 4, RAIN_TSERIES = 1, RAIN_FILE = 2, DUMMY = 1, &
         & CIRCULAR = 2, FILLED_CIRCULAR = 3, RECT_CLOSED = 4, RECT_OPEN = 5, &
         & TRAPEZOIDAL = 6, TRIANGULAR = 7, PARABOLIC = 8, POWERFUNC = 9, &
         & RECT_TRIANG = 10, RECT_ROUND = 11, MOD_BASKET = 12, &
         & HORIZ_ELLIPSE = 13, VERT_ELLIPSE = 14, ARCH = 15, EGGSHAPED = 16, &
         & HORSESHOE = 17, GOTHIC = 18, CATENARY = 19, SEMIELLIPTICAL = 20, &
         & BASKETHANDLE = 21, SEMICIRCULAR = 22, IRREGULAR = 23, CUSTOM = 24, &
         & FORCE_MAIN = 25, US = 1, SI = 2, CFS = 1, GPM = 2, MGD = 3, CMS = 4, &
         & LPS = 5, MLD = 6, MG = 1, UG = 2, E_COUNT = 3, RAINFALL = 1, &
         & RAINDEPTH = 2, EVAPRATE = 3, LENGTH = 4
   INTEGER(KIND=INT8), PARAMETER :: LANDAREA = 5, VOLUME = 6, WINDSPEED = 7, TEMPERATURE = 8, MASS &
         = &
         9, &
         & GWFLOW = 10, FLOW = 11, MAX_SUBCATCH_RESULTS = 7, &
         & SUBCATCH_RAINFALL = 1, SUBCATCH_SNOWDEPTH = 2, SUBCATCH_LOSSES = 3, &
         & SUBCATCH_RUNOFF = 4, SUBCATCH_GW_FLOW = 5, SUBCATCH_GW_ELEV = 6, &
         & SUBCATCH_WASHOFF = 7, MAX_NODE_RESULTS = 7, NODE_DEPTH = 1, &
         & NODE_HEAD = 2, NODE_VOLUME = 3, NODE_LATFLOW = 4, NODE_INFLOW = 5, &
         & NODE_OVERFLOW = 6, NODE_QUAL = 7, MAX_LINK_RESULTS = 6, &
         & LINK_FLOW = 1, LINK_DEPTH = 2, LINK_VELOCITY = 3, LINK_FROUDE = 4, &
         & LINK_CAPACITY = 5, LINK_QUAL = 6, MAX_SYS_RESULTS = 14, &
         & SYS_TEMPERATURE = 1, SYS_RAINFALL = 2, SYS_SNOWDEPTH = 3, &
         & SYS_LOSSES = 4, SYS_RUNOFF = 5, SYS_DWFLOW = 6, SYS_GWFLOW = 7, &
         & SYS_IIFLOW = 8, SYS_EXFLOW = 9, SYS_INFLOW = 10, SYS_FLOODING = 11, &
         & SYS_OUTFLOW = 12, SYS_STORAGE = 13, SYS_EVAPORATION = 14, &
         & MAX_FLOW_CLASSES = 7, DRY = 1, UP_DRY = 2, DN_DRY = 3, &
         & SUBCRITICAL = 4, SUPCRITICAL = 5, UP_CRITICAL = 6, DN_CRITICAL = 7, &
         & BUILDUP_LOAD = 1, DEPOSITION_LOAD = 2, SWEEPING_LOAD = 3, &
         & BMP_REMOVAL_LOAD = 4, INFIL_LOAD = 5, RUNOFF_LOAD = 6, &
         & RAINFALL_INTENSITY = 1, RAINFALL_VOLUME = 2, CUMULATIVE_RAINFALL = 3, &
         & NO_TEMP = 1, TSERIES_TEMP = 2, FILE_TEMP = 3, MONTHLY_WIND = 1, &
         & FILE_WIND = 2, CONSTANT_EVAP = 1, MONTHLY_EVAP = 2, &
         & TIMESERIES_EVAP = 3, TEMPERATURE_EVAP = 4, FILE_EVAP = 5, &
         & RECOVERY = 6, DRYONLY = 7, PER_AREA = 1, PER_CURB = 2, &
         & NO_BUILDUP = 1, POWER_BUILDUP = 2, EXPON_BUILDUP = 3, &
         & SATUR_BUILDUP = 4
   INTEGER(KIND=INT8), PARAMETER :: EXTERNAL_BUILDUP = 5, NO_WASHOFF = 1, EXPON_WASHOFF = 2, &
         & RATING_WASHOFF = 3, EMC_WASHOFF = 4, IMPERV0 = 1, IMPERV1 = 2, &
         & PERV = 3, TO_OUTLET = 1, TO_IMPERV = 2, TO_PERV = 3, NO_ROUTING = 1, &
         & SF = 2, KW = 3, EKW = 4, DW = 5, H_W = 1, D_W = 2, DEPTH_OFFSET = 1, &
         & ELEV_OFFSET = 2, NORMAL = 1, MODIFIED = 2, SWMM5 = 1, SWMM3 = 2, &
         & SWMM4 = 3, SLOPE = 1, FROUDE = 2, BOTH = 3, NO_DAMPING = 1, &
         & PARTIAL_DAMPING = 2, FULL_DAMPING = 3, EXTERNAL_INFLOW = 1, &
         & DRY_WEATHER_INFLOW = 2, WET_WEATHER_INFLOW = 3, &
         & GROUNDWATER_INFLOW = 4, RDII_INFLOW = 5, FLOW_INFLOW = 6, &
         & CONCEN_INFLOW = 7, MASS_INFLOW = 8, MONTHLY_PATTERN = 1, &
         & DAILY_PATTERN = 2, HOURLY_PATTERN = 3, WEEKEND_PATTERN = 4, &
         & FREE_OUTFALL = 1, NORMAL_OUTFALL = 2, FIXED_OUTFALL = 3, &
         & TIDAL_OUTFALL = 4, TIMESERIES_OUTFALL = 5, TABULAR = 1, &
         & FUNCTIONAL = 2, CSTR = 1, PLUG = 2, REMOVAL = 1, CONCEN = 2, &
         & CUTOFF_DIVIDER = 1, TABULAR_DIVIDER = 2, WEIR_DIVIDER = 3, &
         & OVERFLOW_DIVIDER = 4, TYPE1_PUMP = 1, TYPE2_PUMP = 2, TYPE3_PUMP = 3, &
         & TYPE4_PUMP = 4, IDEAL_PUMP = 5, SIDE_ORIFICE = 1, BOTTOM_ORIFICE = 2, &
         & TRANSVERSE_WEIR = 1, SIDEFLOW_WEIR = 2, VNOTCH_WEIR = 3, &
         & TRAPEZOIDAL_WEIR = 4, STORAGE_CURVE = 1, DIVERSION_CURVE = 2, &
         & TIDAL_CURVE = 3, RATING_CURVE = 4, CONTROL_CURVE = 5, &
         & SHAPE_CURVE = 6, PUMP1_CURVE = 7, PUMP2_CURVE = 8, PUMP3_CURVE = 9, &
         & PUMP4_CURVE = 10, S_TITLE = 1
   INTEGER(KIND=INT8), PARAMETER :: S_OPTION = 2, S_FILE = 3, S_RAINGAGE = 4, S_TEMP = 5, S_EVAP = &
         5, &
         & S_SUBCATCH = 7, S_SUBAREA = 8, S_INFIL = 9, S_AQUIFER = 10, &
         & S_GROUNDWATER = 11, S_SNOWMELT = 12, S_JUNCTION = 13, S_OUTFALL = 14, &
         & S_STORAGE = 15, S_DIVIDER = 16, S_CONDUIT = 17, S_PUMP = 18, &
         & S_ORIFICE = 19, S_WEIR = 20, S_OUTLET = 21, S_XSECTION = 22, &
         & S_TRANSECT = 23, S_LOSSES = 24, S_CONTROL = 25, S_POLLUTANT = 26, &
         & S_LANDUSE = 27, S_BUILDUP = 28, S_WASHOFF = 29, S_COVERAGE = 30, &
         & S_INFLOW = 31, S_DWF = 32, S_PATTERN = 33, S_RDII = 34, &
         & S_UNITHYD = 35, S_LOADING = 36, S_TREATMENT = 37, S_CURVE = 38, &
         & S_TIMESERIES = 39, S_REPORT = 40, S_COORDINATE = 41, S_VERTICES = 42, &
         & S_POLYGON = 43, S_LABEL = 44, S_SYMBOL = 45, S_BACKDROP = 46, &
         & S_TAG = 47, S_PROFILE = 48, S_MAP = 49, S_LID_CONTROL = 50, &
         & S_LID_USAGE = 51, FLOW_UNITS = 1, INFIL_MODEL = 2, ROUTE_MODEL = 3, &
         & START_DATE = 4, START_TIME = 5, END_DATE = 6, END_TIME = 7, &
         & REPORT_START_DATE = 8, REPORT_START_TIME = 9, SWEEP_START = 10, &
         & SWEEP_END = 11, START_DRY_DAYS = 12, WET_STEP = 13, DRY_STEP = 14, &
         & ROUTE_STEP = 15, REPORT_STEP = 16, ALLOW_PONDING = 17, &
         & INERT_DAMPING = 18, SLOPE_WEIGHTING = 19, VARIABLE_STEP = 20, &
         & NORMAL_FLOW_LTD = 21, LENGTHENING_STEP = 22, MIN_SURFAREA = 23, &
         & E_COMPATIBILITY = 24, SKIP_STEADY_STATE = 25, TEMPDIR = 26, &
         & IGNORE_RAINFALL = 27, FORCE_MAIN_EQN = 28, LINK_OFFSETS = 29, &
         & MIN_SLOPE = 30
   INTEGER(KIND=INT8), PARAMETER :: IGNORE_SNOWMELT = 31, IGNORE_GWATER = 32, IGNORE_ROUTING = 33, &
         & IGNORE_QUALITY = 34, NO = 1, YES = 2, E_NONE = 1, E_ALL = 2, SOME = 3
   PUBLIC :: ALLOW_PONDING, ARCH, BASKETHANDLE, BMP_REMOVAL_LOAD, BOTH, BOTTOM_ORIFICE, &
         & BUILDUP_LOAD, CATENARY, CFS, CIRCULAR, CMS, CONCEN, CONCEN_INFLOW, CONSTANT_EVAP, &
         & CONTROL, CONTROL_CURVE, CSTR, CUMULATIVE_RAINFALL, CUSTOM, CUTOFF_DIVIDER, &
         & DAILY_PATTERN, DEPOSITION_LOAD, DEPTH_OFFSET, DIVERSION_CURVE, DN_CRITICAL, DN_DRY, &
         & DRY, DRYONLY, DRY_STEP, DRY_WEATHER_INFLOW, DUMMY, DW, D_W, EGGSHAPED, EKW, &
         & ELEV_OFFSET, EMC_WASHOFF, END_DATE, END_TIME, EVAPRATE, EXPON_BUILDUP, EXPON_WASHOFF, &
         & EXTERNAL_BUILDUP, EXTERNAL_INFLOW, E_ALL, E_AQUIFER, E_COMPATIBILITY, E_CONDUIT, &
         & E_COUNT, E_CURVE, E_DIVIDER, E_GAGE, E_LANDUSE, E_NODE, E_NONE, E_ORIFICE, E_OUTFALL, &
         & E_OUTLET, E_POLLUT, E_PUMP, E_SHAPE, E_SNOWMELT, E_STORAGE, E_SUBCATCH, E_TRANSECT, &
         & E_TSERIES, E_UNITHYD, E_WEIR, FILE_EVAP, FILE_TEMP, FILE_WIND, FILLED_CIRCULAR, &
         & FIXED_OUTFALL, FLOW, FLOW_INFLOW, FLOW_UNITS, FORCE_MAIN, FORCE_MAIN_EQN, &
         & FREE_OUTFALL, FROUDE
   PUBLIC :: FULL_DAMPING, FUNCTIONAL, GOTHIC, GPM, GROUNDWATER_INFLOW, GWFLOW, HORIZ_ELLIPSE, &
         & HORSESHOE, HOTSTART_FILE, HOURLY_PATTERN, H_W, IDEAL_PUMP, IGNORE_GWATER, &
         & IGNORE_QUALITY, IGNORE_RAINFALL, IGNORE_ROUTING, IGNORE_SNOWMELT, IMPERV0, IMPERV1, &
         & INERT_DAMPING, INFIL_LOAD, INFIL_MODEL, INFLOWS_FILE, IRREGULAR, JUNCTION, KW, &
         & LANDAREA, LENGTH, LENGTHENING_STEP, LID, LINK, LINK_CAPACITY, LINK_DEPTH, LINK_FLOW, &
         & LINK_FROUDE, LINK_OFFSETS, LINK_QUAL, LINK_VELOCITY, LPS, MASS, MASS_INFLOW, &
         & MAX_FLOW_CLASSES, MAX_LINK_RESULTS, MAX_LINK_TYPES, MAX_NODE_RESULTS, MAX_NODE_TYPES, &
         & MAX_OBJ_TYPES, MAX_SUBCATCH_RESULTS, MAX_SYS_RESULTS, MG, MGD, MIN_SLOPE, &
         & MIN_SURFAREA, MLD, MODIFIED, MOD_BASKET, MONTHLY_EVAP, MONTHLY_PATTERN, MONTHLY_WIND, &
         & NO, NODE_DEPTH, NODE_HEAD, NODE_INFLOW, NODE_LATFLOW, NODE_OVERFLOW, NODE_QUAL, &
         & NODE_VOLUME, NORMAL, NORMAL_FLOW_LTD, NORMAL_OUTFALL, NO_BUILDUP, NO_DAMPING, &
         & NO_FILE, NO_ROUTING, NO_TEMP, NO_WASHOFF, OUTFLOWS_FILE, OVERFLOW_DIVIDER, PARABOLIC, &
         & PARTIAL_DAMPING
   PUBLIC :: PERV, PER_AREA, PER_CURB, PLUG, POWERFUNC, POWER_BUILDUP, PUMP1_CURVE, PUMP2_CURVE, &
         & PUMP3_CURVE, PUMP4_CURVE, RAINDEPTH, RAINFALL, RAINFALL_FILE, RAINFALL_INTENSITY, &
         & RAINFALL_VOLUME, RAIN_FILE, RAIN_TSERIES, RATING_CURVE, RATING_WASHOFF, RDII_FILE, &
         & RDII_INFLOW, RECOVERY, RECT_CLOSED, RECT_OPEN, RECT_ROUND, RECT_TRIANG, REMOVAL, &
         & REPORT_START_DATE, REPORT_START_TIME, REPORT_STEP, ROUTE_MODEL, ROUTE_STEP, &
         & RUNOFF_FILE, RUNOFF_LOAD, SATUR_BUILDUP, SAVE_FILE, SCRATCH_FILE, SEMICIRCULAR, &
         & SEMIELLIPTICAL, SF, SHAPE_CURVE, SI, SIDEFLOW_WEIR, SIDE_ORIFICE, SKIP_STEADY_STATE, &
         & SLOPE, SLOPE_WEIGHTING, SOME, START_DATE, START_DRY_DAYS, START_TIME, STORAGE_CURVE, &
         & SUBCATCH_GW_ELEV, SUBCATCH_GW_FLOW, SUBCATCH_LOSSES, SUBCATCH_RAINFALL, &
         & SUBCATCH_RUNOFF, SUBCATCH_SNOWDEPTH, SUBCATCH_WASHOFF, SUBCRITICAL, SUPCRITICAL, &
         & SWEEPING_LOAD, SWEEP_END, SWEEP_START, SWMM3, SWMM4, SWMM5, SYS_DWFLOW, &
         & SYS_EVAPORATION, SYS_EXFLOW, SYS_FLOODING, SYS_GWFLOW, SYS_IIFLOW, SYS_INFLOW, &
         & SYS_LOSSES, SYS_OUTFLOW, SYS_RAINFALL, SYS_RUNOFF, SYS_SNOWDEPTH, SYS_STORAGE
   PUBLIC :: SYS_TEMPERATURE, S_AQUIFER, S_BACKDROP, S_BUILDUP, S_CONDUIT, S_CONTROL, &
         & S_COORDINATE, S_COVERAGE, S_CURVE, S_DIVIDER, S_DWF, S_EVAP, S_FILE, S_GROUNDWATER, &
         & S_INFIL, S_INFLOW, S_JUNCTION, S_LABEL, S_LANDUSE, S_LID_CONTROL, S_LID_USAGE, &
         & S_LOADING, S_LOSSES, S_MAP, S_OPTION, S_ORIFICE, S_OUTFALL, S_OUTLET, S_PATTERN, &
         & S_POLLUTANT, S_POLYGON, S_PROFILE, S_PUMP, S_RAINGAGE, S_RDII, S_REPORT, S_SNOWMELT, &
         & S_STORAGE, S_SUBAREA, S_SUBCATCH, S_SYMBOL, S_TAG, S_TEMP, S_TIMESERIES, S_TITLE, &
         & S_TRANSECT, S_TREATMENT, S_UNITHYD, S_VERTICES, S_WASHOFF, S_WEIR, S_XSECTION, &
         & TABULAR, TABULAR_DIVIDER, TEMPDIR, TEMPERATURE, TEMPERATURE_EVAP, TIDAL_CURVE, &
         & TIDAL_OUTFALL, TIMEPATTERN, TIMESERIES_EVAP, TIMESERIES_OUTFALL, TO_IMPERV, &
         & TO_OUTLET, TO_PERV, TRANSVERSE_WEIR, TRAPEZOIDAL, TRAPEZOIDAL_WEIR, TRIANGULAR, &
         & TSERIES_TEMP, TYPE1_PUMP, TYPE2_PUMP, TYPE3_PUMP, TYPE4_PUMP, UG, UP_CRITICAL, &
         & UP_DRY, US, USE_FILE, VARIABLE_STEP
   PUBLIC :: VERT_ELLIPSE, VNOTCH_WEIR, VOLUME, WEEKEND_PATTERN, WEIR_DIVIDER, WET_STEP, &
         & WET_WEATHER_INFLOW, WINDSPEED, YES
   !
   ! End of declarations
   !
   !-----------------------------------------------------------------------------
   !   enums.h !TZ: should be combined with const.f95
   !
   !   Project: EPA SWMM5
   !   Version: 5.0
   !   Date:    6/19/07   (Build 5.0.010)
   !            2/8/08    (Build 5.0.012)
   !            3/11/08   (Build 5.0.013)
   !            1/21/09   (Build 5.0.014)
   !            6/22/09   (Build 5.0.016)
   !            07/30/10  (Build 5.0.019)
   !   Author:  L. Rossman
   !
   !   Enumerated variables
   !-----------------------------------------------------------------------------

   !-------------------------------------
   ! Names of major object types
   !-------------------------------------
   !enum ObjectType {

   !kind= 1
   ! rain gage
   ! subcatchment
   ! conveyance system node
   ! conveyance system link
   ! pollutant
   ! land use category
   ! dry weather flow time pattern
   ! generic table of values
   ! generic time series of values
   ! conveyance system control rules
   ! irregular channel cross-section
   ! groundwater aquifer
   ! RDII unit hydrograph
   ! snowmelt parameter set
   ! custom conduit shape                 !(5.0.010 - LR)
   ! LID treatment units                  !(5.0.019 - LR)
   !     };

   !-------------------------------------
   ! Names of Node sub-types
   !-------------------------------------
   !enum NodeType {
   !     };

   !-------------------------------------
   ! Names of Link sub-types
   !-------------------------------------
   !enum LinkType {
   !     };

   !-------------------------------------
   ! File types
   !-------------------------------------
   !enum FileType {
   !(5.0.019 - LR)
   ! rainfall file
   ! runoff file
   ! hotstart file
   ! RDII file
   ! inflows interface file
   !     };

   !-------------------------------------
   ! File usage types
   !-------------------------------------
   !enum FileUsageType {
   ! outflows interface file
   ! no file usage
   ! use temporary scratch file
   ! use previously saved file
   !     };

   !-------------------------------------
   ! Rain gage data types
   !-------------------------------------
   !enum GageDataType {
   ! save file currently in use
   ! rainfall from user-supplied time series
   !     };

   !-------------------------------------
   ! Cross section shape types
   !-------------------------------------
   !enum XsectType {
   ! rainfall from external file
   ! 0
   ! 1      closed
   ! 2      closed
   ! 3      closed
   ! 4
   ! 5
   ! 6
   ! 7
   ! 8
   ! 9
   ! 10
   ! 11
   ! 12     closed
   ! 13     closed
   ! 14     closed
   ! 15     closed
   ! 16     closed
   ! 17     closed
   ! 18     closed
   ! 19     closed
   ! 20     closed
   ! 21     closed
   ! 22
   ! 23     closed    !(5.0.010 - LR)
   !     };

   !-------------------------------------
   ! Measurement units types
   !-------------------------------------
   !enum UnitsType {
   ! 24     closed    !(5.0.010 - LR)
   ! US units
   !     };

   !enum FlowUnitsType {
   ! SI (metric) units
   ! cubic feet per second
   ! gallons per minute
   ! million gallons per day
   ! cubic meters per second
   ! liters per second
   !     };

   !enum ConcUnitsType {
   ! million liters per day
   ! Milligrams / L
   ! Micrograms / L
   !     };

   !--------------------------------------
   ! Quantities requiring unit conversions
   !--------------------------------------
   !enum ConversionType {
   ! Counts / L
   !(5.0.010 - LR)
   !     };

   !-------------------------------------
   ! Computed subcatchment quantities
   !-------------------------------------
   !#define MAX_SUBCATCH_RESULTS 7
   !enum SubcatchResultType {
   ! Flow must always be listed last
   ! rainfall intensity
   ! snow depth
   ! total losses (evap + infil)
   ! runoff flow rate
   ! groundwater flow rate to node
   ! elevation of saturated gw table
   !     };

   !-------------------------------------
   ! Computed node quantities
   !-------------------------------------
   !#define MAX_NODE_RESULTS 7
   !enum NodeResultType {
   ! pollutant washoff concentration
   ! water depth above invert
   ! hydraulic head
   ! volume stored & ponded
   ! lateral inflow rate
   ! total inflow rate
   ! overflow rate
   !     };

   !-------------------------------------
   ! Computed link quantities
   !-------------------------------------
   !#define MAX_LINK_RESULTS 6
   !enum LinkResultType {
   ! concentration of each pollutant
   ! flow rate
   ! flow depth
   ! flow velocity
   ! Froude number
   ! ratio of depth to full depth
   !     };

   !-------------------------------------
   ! System-wide flow quantities
   !-------------------------------------
   !#define MAX_SYS_RESULTS 14                                                     !(5.0.016 - LR)
   ! concentration of each pollutant
   !enum SysFlowType {
   !(5.0.016 - LR)
   ! air temperature
   ! rainfall intensity
   ! snow depth
   ! evap + infil
   ! runoff flow
   ! dry weather inflow
   ! ground water inflow
   ! RDII inflow
   ! external inflow
   ! total lateral inflow
   ! flooding outflow
   ! outfall outflow
   ! storage volume
   !    };

   !-------------------------------------
   ! Conduit flow classifications
   !-------------------------------------
   !#define MAX_FLOW_CLASSES 7
   !enum FlowClassType {
   ! evaporation                          !(5.0.016 - LR)
   ! dry conduit
   ! upstream end is dry
   ! downstream end is dry
   ! sub-critical flow
   ! super-critical flow
   ! free-fall at upstream end
   !     };

   !-------------------------------------
   ! Surface pollutant loading categories
   !-------------------------------------
   !enum LoadingType {
   ! free-fall at downstream end
   ! pollutant buildup load
   ! rainfall deposition load
   ! load removed by sweeping
   ! load removed by BMPs
   ! runon load removed by infiltration
   !     };

   !-------------------------------------
   ! Input data options
   !-------------------------------------
   !enum RainfallType {
   ! load removed by runoff
   ! rainfall expressed as intensity
   ! rainfall expressed as volume
   !     };

   !enum TempType {
   ! rainfall expressed as cumulative volume
   ! no temperature data supplied
   ! temperatures come from time series
   !     };

   !enum  WindType {
   ! temperatures come from file
   ! wind speed varies by month
   !     };

   !enum EvapType {
   ! wind speed comes from file
   ! constant evaporation rate
   ! evaporation rate varies by month
   ! evaporation supplied by time series
   ! evaporation from daily temperature   !(5.0.016 - LR)
   ! evaporation comes from file
   ! soil recovery pattern                !(5.0.014 - LR)
   !     };

   !enum NormalizerType {
   ! evap. allowed only in dry periods    !(5.0.019 - LR)
   ! buildup is per unit or area
   !     };

   !enum BuildupType {
   ! buildup is per unit of curb length
   ! no buildup
   ! power function buildup equation
   ! exponential function buildup equation
   ! saturation function buildup equation
   !     };

   !enum WashoffType {
   ! external time series buildup         !(5.0.019 - LR)
   ! no washoff
   ! exponential washoff equation
   ! rating curve washoff equation
   !     };

   !!  InfilType now defined in infil.h  !!                                  !(5.0.019 - LR)

   !enum  SubAreaType {
   ! event mean concentration washoff
   ! impervious w/o depression storage
   ! impervious w/ depression storage
   !     };

   !enum RunoffRoutingType {
   ! pervious
   ! perv & imperv runoff goes to outlet
   ! perv runoff goes to imperv area
   !     };

   !enum RouteModelType {
   ! imperv runoff goes to perv subarea
   ! no routing                           !(5.0.010 - LR)
   ! steady flow model
   ! kinematic wave model
   ! extended kin. wave model
   !     };

   !enum ForceMainType {                                                          !(5.0.010 - LR)
   ! dynamic wave model
   ! Hazen-Williams eqn.                  !(5.0.010 - LR)
   !     };

   !enum OffsetType {                                                             !(5.0.012 - LR)
   ! Darcy-Weisbach eqn.                  !(5.0.010 - LR)
   ! offset measured as depth             !(5.0.012 - LR)

   !enum KinWaveMethodType {
   ! offset measured as elevation         !(5.0.012 - LR)
   ! normal method

   !enum CompatibilityType {
   ! modified method
   ! SWMM 5 weighting for area & hyd. radius
   ! SWMM 3 weighting

   !enum NormalFlowType {                                                         !(5.0.010 - LR)
   ! SWMM 4 weighting
   ! based on slope only                  !(5.0.010 - LR)
   ! based on Fr only                     !(5.0.010 - LR)

   !enum InertialDampingType {
   ! based on slope & Fr                  !(5.0.010 - LR)
   ! no inertial damping                  !(5.0.013 - LR)
   ! partial damping                      !(5.0.013 - LR)

   !enum InflowType {
   ! full damping                         !(5.0.013 - LR)
   ! user-supplied external inflow
   ! user-supplied dry weather inflow
   ! computed runoff inflow
   ! computed groundwater inflow
   ! computed I&I inflow
   ! inflow parameter is flow
   ! inflow parameter is pollutant concen.

   !enum PatternType {
   ! inflow parameter is pollutant mass
   ! DWF multipliers for each month
   ! DWF multipliers for each day of week
   ! DWF multipliers for each hour of day

   !enum OutfallType {
   ! hourly multipliers for week end days
   ! critical depth outfall condition
   ! normal flow depth outfall condition
   ! fixed depth outfall condition
   ! variable tidal stage outfall condition

   !enum StorageType {
   ! variable time series outfall depth
   ! area v. depth from table

   !enum ReactorType {
   ! area v. depth from power function
   ! completely mixed reactor

   !enum TreatmentType {
   ! plug flow reactor
   ! treatment stated as a removal

   !enum DividerType {
   ! treatment stated as effluent concen.
   ! diverted flow is excess of cutoff flow
   ! table of diverted flow v. inflow
   ! diverted flow proportional to excess flow

   !enum PumpCurveType {
   ! diverted flow is flow > full conduit flow
   ! flow varies stepwise with wet well volume
   ! flow varies stepwise with inlet depth
   ! flow varies with head delivered
   ! flow varies with inlet depth

   !enum OrificeType {
   ! outflow equals inflow                !(5.0.010 - LR)
   ! side orifice

   !enum WeirType {
   ! bottom orifice
   ! transverse weir
   ! side flow weir
   ! V-notch (triangular) weir

   !enum CurveType {
   ! trapezoidal weir
   ! surf. area v. depth for storage node
   ! diverted flow v. inflow for divider node
   ! water elev. v. hour of day for outfall
   ! flow rate v. head for outlet link
   ! control setting v. controller variable
   ! width v. depth for custom x-section  !(5.0.010 - LR)
   ! flow v. wet well volume for pump
   ! flow v. depth for pump (discrete)
   ! flow v. head for pump (continuous)

   !enum InputSectionType {
   ! flow v. depth for pump (continuous)

   !enum InputOptionType {

   !enum  NoYesType {

   !enum  NoneAllType {
END MODULE enums !(5.0.019 - LR)
