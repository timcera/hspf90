MODULE text
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   CHARACTER(*), PARAMETER :: FMT01 = "NL Correct syntax is:NL swmm5 <input file> <report" // &
         &" file> <output file>NL", &
         &FMT02 = "NL... EPA-SWMM 5.0 (Build 5.0.022)NL", &
         &FMT03 = " There are errors.NL", FMT04 = " There are warnings.NL", &
         & FMT05 = "NL     ", FMT06 = "NL o  Retrieving project data", &
         &FMT07 = "NL o  Writing output report", &
         &FMT08 = "NL  EPA STORM WATER MANAGEMENT MODEL - VERSION 5.0" // &
         &" (Build 5.0.022)", FMT09 = "NL " // &
         &" --------------------------------------------------------------", &
         & FMT10 = "NL     ", FMT11 = "NL    Cannot use duplicate file names.", &
         & FMT12 = "NL    Cannot open input file ", &
         &FMT13 = "NL    Cannot open report file ", &
         &FMT14 = "NL    Cannot open output file ", &
         &FMT15 = "NL    Cannot open temporary output file", &
         &FMT16 = "NL  ERROR %d detected. Execution halted.", &
         &FMT17 = "at line %d of input file:", &
         &FMT18 = "at line %d of %s] section:", &
         &FMT19 = "NL  Maximum error count exceeded.", &
         &FMT20 = "NLNL  Analysis begun on:  %s", &
         &FMT20A = "  Analysis ended on:  %s", &
         &FMT21 = "  Total elapsed time: ", &
         &WARN01 = "WARNING 01: wet weather time step reduced to" // &
         &" recording interval for Rain Gage", &
         &WARN02 = "WARNING 02: maximum depth increased for Node", &
         &WARN03 = "WARNING 03: negative offset ignored for Link", &
         &WARN04 = "WARNING 04: minimum elevation drop used for Conduit", &
         & WARN05 = "WARNING 05: minimum slope used for Conduit", &
         &WARN06 = "WARNING 06: dry weather time step increased to the" // &
         &" wet weather time step", &
         &WARN07 = "WARNING 07: routing time step reduced to the wet" // &
         &" weather time step", &
         &WARN08 = "WARNING 08: elevation drop exceeds length for Conduit", &
         & WARN09 = "WARNING 09: time series interval greater than record" // &
         &" interval for Rain Gage", W_FLOW_UNITS = "FLOW_UNITS         ", &
         & W_INFIL_MODEL = "INFILTRATION       ", &
         &W_ROUTE_MODEL = "FLOW_ROUTING       ", &
         &W_START_DATE = "START_DATE         ", &
         &W_START_TIME = "START_TIME         ", &
         &W_END_DATE = "END_DATE           ", &
         &W_END_TIME = "END_TIME           ", &
         &W_REPORT_START_DATE = "REPORT_START_DATE  ", &
         &W_REPORT_START_TIME = "REPORT_START_TIME  ", &
         &W_SWEEP_START = "SWEEP_START        ", &
         &W_SWEEP_END = "SWEEP_END          ", &
         &W_START_DRY_DAYS = "DRY_DAYS           ", &
         &W_WET_STEP = "WET_STEP           ", &
         &W_DRY_STEP = "DRY_STEP           ", &
         &W_ROUTE_STEP = "ROUTING_STEP       ", &
         &W_REPORT_STEP = "REPORT_STEP        ", &
         &W_ALLOW_PONDING = "ALLOW_PONDING      ", &
         &W_INERT_DAMPING = "INERTIAL_DAMPING   ", &
         &W_SLOPE_WEIGHTING = "SLOPE_WEIGHTING    ", &
         &W_VARIABLE_STEP = "VARIABLE_STEP      ", &
         &W_NORMAL_FLOW_LTD = "NORMAL_FLOW_LIMITED", &
         &W_LENGTHENING_STEP = "LENGTHENING_STEP   ", &
         &W_MIN_SURFAREA = "MIN_SURFAREA       ", &
         &W_COMPATIBILITY = "COMPATIBILITY      ", &
         &W_SKIP_STEADY_STATE = "SKIP_STEADY_STATE  ", &
         &W_TEMPDIR = "TEMPDIR            ", &
         &W_IGNORE_RAINFALL = "IGNORE_RAINFALL    ", &
         &W_FORCE_MAIN_EQN = "FORCE_MAIN_EQUATION", &
         &W_LINK_OFFSETS = "LINK_OFFSETS       ", &
         &W_MIN_SLOPE = "MIN_SLOPE          ", &
         &W_IGNORE_SNOWMELT = "IGNORE_SNOWMELT    ", &
         &W_IGNORE_GWATER = "IGNORE_GROUNDWATER ", &
         &W_IGNORE_ROUTING = "IGNORE_ROUTING     ", &
         &W_IGNORE_QUALITY = "IGNORE_QUALITY     ", &
         &W_CFS = "CFS                ", W_GPM = "GPM                ", &
         & W_MGD = "MGD                ", W_CMS = "CMS                ", &
         & W_LPS = "LPS                ", W_MLD = "MLD                ", &
         &W_NF = "NF                 ", W_KW = "KW                 ", &
         &W_EKW = "EKW                ", W_DW = "DW                 ", &
         & W_STEADY = "STEADY             ", W_KINWAVE = "KINWAVE            ", &
         & W_XKINWAVE = "XKINWAVE           ", &
         &W_DYNWAVE = "DYNWAVE            ", W_HORTON = "HORTON             "
   CHARACTER(*), PARAMETER :: W_GREEN_AMPT = "GREEN_AMPT         ", &
         &W_CURVE_NUMEBR = "CURVE_NUMBER       ", &
         &W_SLOPE = "SLOPE              ", W_FROUDE = "FROUDE             ", &
         & W_BOTH = "BOTH               ", W_WINDSPEED = "WINDSPEED          ", &
         & W_SNOWMELT = "SNOWMELT           ", W_ADC = "ADC                ", &
         & W_PLOWABLE = "PLOWABLE           ", &
         &W_CONSTANT = "CONSTANT           ", &
         &W_TIMESERIES = "TIMESERIES         ", &
         &W_TEMPERATURE = "TEMPERATURE        ", &
         &W_FILE = "FILE               ", W_RECOVERY = "RECOVERY           ", &
         & W_DRYONLY = "DRY_ONLY           ", &
         & W_MONTHLY = "MONTHLY            ", W_DAILY = "DAILY              ", &
         & W_HOURLY = "HOURLY             ", W_WEEKEND = "WEEKEND            ", &
         & W_INTENSITY = "INTENSITY          ", &
         &W_VOLUME = "VOLUME             ", &
         &W_CUMULATIVE = "CUMULATIVE         ", &
         &W_SHORT = "SHORT              ", W_MEDIUM = "MEDIUM             ", &
         & W_LONG = "LONG               ", W_OUTLET = "OUTLET             ", &
         & W_IMPERV = "IMPERV             ", W_PERV = "PERV               ", &
         & W_FREE = "FREE               ", W_FIXED = "FIXED              ", &
         & W_CRITICAL = "CRITICAL           ", &
         & W_NORMAL = "NORMAL             ", &
         &W_FUNCTIONAL = "FUNCTIONAL         ", &
         &W_TABULAR = "TABULAR            ", W_CUTOFF = "CUTOFF             ", &
         & W_OVERFLOW = "OVERFLOW           ", W_TYPE1 = "TYPE1              ", &
         & W_TYPE2 = "TYPE2              ", W_TYPE3 = "TYPE3              ", &
         & W_TYPE4 = "TYPE4              ", W_IDEAL = "IDEAL              ", &
         & W_DEPTH = "DEPTH              ", W_HEAD = "HEAD               ", &
         & W_SIDE = "SIDE               ", W_BOTTOM = "BOTTOM             ", &
         & W_TRANSVERSE = "TRANSVERSE         ", &
         &W_SIDEFLOW = "SIDEFLOW           ", &
         & W_VNOTCH = "V-NOTCH            ", W_DUMMY = "DUMMY              ", &
         & W_CIRCULAR = "CIRCULAR           ", &
         &W_FILLED_CIRCULAR = "FILLED_CIRCULAR    ", &
         &W_RECT_CLOSED = "RECT_CLOSED        ", &
         &W_RECT_OPEN = "RECT_OPEN          ", &
         &W_TRAPEZOIDAL = "TRAPEZOIDAL        ", &
         &W_TRIANGULAR = "TRIANGULAR         ", &
         &W_PARABOLIC = "PARABOLIC          ", &
         &W_POWERFUNC = "POWER              ", &
         &W_RECT_TRIANG = "RECT_TRIANGULAR    ", &
         &W_RECT_ROUND = "RECT_ROUND         ", &
         &W_MOD_BASKET = "MODBASKETHANDLE    ", &
         &W_HORIZELLIPSE = "HORIZ_ELLIPSE      ", &
         &W_VERTELLIPSE = "VERT_ELLIPSE       ", &
         &W_ARCH = "ARCH               ", W_EGGSHAPED = "EGG                ", &
         & W_HORSESHOE = "HORSESHOE          ", &
         &W_GOTHIC = "GOTHIC             ", &
         & W_CATENARY = "CATENARY           ", &
         &W_SEMIELLIPTICAL = "SEMIELLIPTICAL     ", &
         &W_BASKETHANDLE = "BASKETHANDLE       ", &
         &W_SEMICIRCULAR = "SEMICIRCULAR       ", &
         &W_IRREGULAR = "IRREGULAR          ", &
         &W_CUSTOM = "CUSTOM             ", &
         &W_FORCE_MAIN = "FORCE_MAIN         ", W_H_W = "H-W                ", &
         & W_D_W = "D-W                ", W_ELEVATION = "ELEVATION          ", &
         & W_NC = "NC                 ", W_X1 = "X1                 ", &
         &W_GR = "GR                 ", W_INCHES = "IN                 "
   CHARACTER(*), PARAMETER :: W_MMETER = "MM                 ", W_MGAL = "10^6 gal           ", &
         & W_MLTRS = "10^6 ltr           ", &
         &W_PONDED_FEET = "Feet               ", &
         &W_PONDED_METERS = "Meters             ", &
         &W_MGPERL = "MG/L               ", W_UGPERL = "UG/L               ", &
         & W_COUNTPERL = "#/L                ", W_MG = "MG                 ", &
         & W_UG = "UG                 ", W_COUNT = "#                  ", &
         & W_LBS = "lbs                ", W_KG = "kg                 ", &
         & W_LOGN = "LogN               ", W_POW = "POW                ", &
         & W_EXP = "EXP                ", W_SAT = "SAT                ", &
         & W_EXT = "EXT                ", W_PER_AREA = "AREA               ", &
         & W_PER_CURB = "CURB               ", W_RC = "RC                 ", &
         & W_EMC = "EMC                ", W_REMOVAL = "REMOVAL            ", &
         & W_RATE = "RATE               ", W_HRT = "HRT                ", &
         & W_DT = "DT                 ", W_AREA = "AREA               ", &
         & W_DIVERSION = "DIVERSION          ", &
         & W_TIDAL = "TIDAL              ", W_RATING = "RATING             ", &
         & W_SHAPE = "SHAPE              ", W_PUMP1 = "PUMP1              ", &
         & W_PUMP2 = "PUMP2              ", W_PUMP3 = "PUMP3              ", &
         & W_PUMP4 = "PUMP4              ", W_INPUT = "INPUT              ", &
         & W_CONTINUITY = "CONTINUITY         ", &
         &W_FLOWSTATS = "FLOWSTATS          ", &
         &W_CONTROLS = "CONTROL            ", &
         &W_NODESTATS = "NODESTATS          ", &
         &W_RAINFALL = "RAINFALL           ", &
         & W_RUNOFF = "RUNOFF             ", &
         & W_HOTSTART = "HOTSTART           ", W_RDII = "RDII               ", &
         & W_ROUTING = "ROUTING            ", &
         & W_INFLOWS = "INFLOWS            ", &
         &W_OUTFLOWS = "OUTFLOWS           ", W_OFF = "OFF                ", &
         & W_ON = "ON                 ", W_NO = "NO                 ", &
         &W_YES = "YES                ", W_NONE = "NONE               ", &
         & W_ALL = "ALL                ", W_SCRATCH = "SCRATCH            ", &
         & W_USE = "USE                ", W_SAVE = "SAVE               ", &
         & W_FULL = "FULL               ", W_PARTIAL = "PARTIAL            ", &
         & W_GAGE = "RAINGAGE           ", W_SUBCATCH = "SUBCATCH           ", &
         & W_NODE = "NODE               ", W_LINK = "LINK               ", &
         & W_POLLUT = "POLLUTANT          ", W_LANDUSE = "LANDUSE            ", &
         & W_TSERIES = "TIME SERIES        ", W_TABLE = "TABLE              ", &
         & W_UNITHYD = "HYDROGRAPH         ", &
         &W_JUNCTION = "JUNCTION           ", &
         &W_OUTFALL = "OUTFALL            ", &
         & W_STORAGE = "STORAGE            ", &
         & W_DIVIDER = "DIVIDER            ", &
         & W_CONDUIT = "CONDUIT            ", W_PUMP = "PUMP               ", &
         & W_ORIFICE = "ORIFICE            ", W_WEIR = "WEIR               ", &
         & W_RULE = "RULE               ", W_IF = "IF                 ", &
         & W_AND = "AND                ", W_OR = "OR                 ", &
         & W_THEN = "THEN               "
   CHARACTER(*), PARAMETER :: W_ELSE = "ELSE               ", W_PRIORITY = &
         "PRIORITY           ", &
         & W_FLOW = "FLOW               ", W_CONCEN = "CONCEN             ", &
         & W_MASS = "MASS               ", W_FEET = "FEET               ", &
         & W_METERS = "METERS             ", W_FPS = "FT/SEC             ", &
         & W_MPS = "M/SEC              ", W_PCNT = "PERCENT            ", &
         & W_ACRE = "acre               ", W_HECTARE = "hectare            ", &
         & WS_TITLE = "[TITLE             ", WS_OPTION = "[OPTION            ", &
         & WS_FILE = "[FILE              ", &
         & WS_RAINGAGE = "[RAINGAGE          ", &
         & WS_TEMP = "[TEMPERATURE       ", WS_EVAP = "[EVAP              ", &
         & WS_SUBCATCH = "[SUBCATCHMENT      ", &
         &WS_SUBAREA = "[SUBAREA           ", &
         & WS_INFIL = "[INFIL             ", &
         & WS_AQUIFER = "[AQUIFER           ", &
         &WS_GROUNDWATER = "[GROUNDWATER       ", &
         &WS_SNOWMELT = "[SNOWPACK          ", &
         &WS_JUNCTION = "[JUNC              ", &
         &WS_OUTFALL = "[OUTFALL           ", &
         &WS_STORAGE = "[STORAGE           ", &
         &WS_DIVIDER = "[DIVIDER           ", &
         &WS_CONDUIT = "[CONDUIT           ", WS_PUMP = "[PUMP              ", &
         & WS_ORIFICE = "[ORIFICE           ", WS_WEIR = "[WEIR              ", &
         & WS_OUTLET = "[OUTLET            ", &
         &WS_XSECTION = "[XSECT             ", &
         &WS_TRANSECT = "[TRANSECT          ", &
         & WS_LOSS = "[LOSS              ", WS_CONTROL = "[CONTROL           ", &
         & WS_POLLUTANT = "[POLLUT            ", &
         &WS_LANDUSE = "[LANDUSE           ", &
         &WS_BUILDUP = "[BUILDUP           ", &
         &WS_WASHOFF = "[WASHOFF           ", &
         &WS_COVERAGE = "[COVERAGE          ", &
         &WS_INFLOW = "[INFLOW            ", WS_DWF = "[DWF               ", &
         & WS_PATTERN = "[PATTERN           ", WS_RDII = "[RDII              ", &
         & WS_UNITHYD = "[HYDROGRAPH        ", &
         &WS_LOADING = "[LOADING           ", &
         &WS_TREATMENT = "[TREATMENT         ", &
         &WS_CURVE = "[CURVE             ", &
         &WS_TIMESERIES = "[TIMESERIES        ", &
         &WS_REPORT = "[REPORT            ", WS_MAP = "[MAP               ", &
         & WS_COORDINATE = "[COORDINATE        ", &
         &WS_VERTICES = "[VERTICES          ", &
         &WS_POLYGON = "[POLYGON           ", &
         &WS_SYMBOL = "[SYMBOL            ", WS_LABEL = "[LABEL             ", &
         & WS_BACKDROP = "[BACKDROP          ", WS_TAG = "[TAG               ", &
         & WS_PROFILE = "[PROFILE           ", &
         &WS_LID_CONTROL = "[LID_CONTROL       ", &
         &WS_LID_USAGE = "[LID_USAGE         "
   !-----------------------------------------------------------------------------
   !   text.h
   !
   !   Project: EPA SWMM5
   !   Version: 5.0
   !   Date:    6/19/07   (Build 5.0.010)
   !            7/16/07   (Build 5.0.011)
   !            2/4/08    (Build 5.0.012)
   !            3/11/08   (Build 5.0.013)
   !            1/21/09   (Build 5.0.014)
   !            4/10/09   (Build 5.0.015)
   !            6/22/09   (Build 5.0.016)
   !            10/7/09   (Build 5.0.017)
   !            11/18/09  (Build 5.0.018)
   !            07/30/10  (Build 5.0.019)
   !            08/23/10  (Build 5.0.020)
   !            09/27/10  (Build 5.0.021)
   !            04/20/11  (Build 5.0.022)
   !   Author:  L. Rossman
   !
   !   Text strings
   !-----------------------------------------------------------------------------

   !(5.0.022 - LR)
   !(5.0.022 - LR)

   ! Warning messages   !(5.0.015 - LR)
   !(5.0.011 - LR)

   ! Analysis Option Keywords
   !(5.0.018 - LR)
   !(5.0.012 - LR)
   !(5.0.014 - LR)
   !(5.0.014 - LR)
   !(5.0.014 - LR)
   !(5.0.014 - LR)

   ! Flow Units

   ! Flow Routing Methods

   ! Infiltration Methods

   ! Normal Flow Criteria                                                        !(5.0.010 - LR)
   !(5.0.014 - LR)
   !(5.0.010 - LR)
   !(5.0.010 - LR)

   ! Snowmelt Data Keywords

   ! Evaporation Data Options
   !(5.0.010 - LR)
   !(5.0.016 - LR)
   !(5.0.014 - LR)

   ! DWF Time Pattern Types

   ! Rainfall Record Types

   ! Unit Hydrograph Types                                                       !(5.0.015 - LR)
   !(5.0.019 - LR)
   !(5.0.015 - LR)
   !(5.0.015 - LR)

   ! Internal Runoff Routing Options

   ! Outfall Node Types
   !character*(*), parameter :: w_TIDAL             = 'TIDAL              '

   ! Flow Divider Node Types

   ! Pump Curve Types
   !(5.0.015 - LR)

   ! Pump Curve Variables
   !character*(*), parameter :: w_VOLUME            = 'VOLUME             '

   ! Orifice Types

   ! Weir Types

   ! Conduit Cross-Section Shapes
   !(5.0.010 - LR)
   !(5.0.010 - LR)
   !(5.0.010 - LR)
   !(5.0.010 - LR)

   ! Link Offset Options                                                         !(5.0.012 - LR)
   !(5.0.010 - LR)
   ! w_DEPTH defined previously.                                        !(5.0.012 - LR)

   ! Transect Data Input Codes

   ! Rain Volume Units

   ! Flow Volume Units                                                           !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.014 - LR)

   ! Ponded Depth Units                                                          !(5.0.019 - LR)
   !(5.0.014 - LR)
   !(5.0.019 - LR)

   ! Concentration Units

   ! Mass Units

   ! Load Units

   ! Pollutant Buildup Functions
   !(5.0.019 - LR)

   ! Normalizing Variables for Pollutant Buildup

   ! Pollutant Washoff Functions
   ! (EXP function defined above)

   ! Treatment Keywords

   ! Curve Types
   !define  w_STORAGE (defined below)
   !(5.0.019 - LR)

   ! Reporting Options

   ! Interface File Types

   ! Miscellaneous Keywords

   ! Major Object Types

   ! Node Sub-Types

   ! Link Sub-Types

   ! Control Rule Keywords

   ! External Inflow Types

   ! Variable Units

   ! Input File Sections
   !(5.0.010 - LR)
   !(5.0.019 - LR)

END MODULE text !(5.0.019 - LR)
