!include 'text.f95'
MODULE keywords
   USE text
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: KWL = 19
   !
   ! Local variable declarations
   !
   CHARACTER(KWL), DIMENSION(5) :: builduptypewords = [W_NONE, W_POW, W_EXP, W_SAT, W_EXT], &
         & linktypewords = [W_CONDUIT, W_PUMP, W_ORIFICE, W_WEIR, &
         & W_OUTLET], oldroutemodelwords = [W_NONE, W_NF, W_KW, W_EKW, &
         & W_DW], outfalltypewords = [W_FREE, W_NORMAL, W_FIXED, W_TIDAL, &
         & W_TIMESERIES], processvarwords = [W_HRT, W_DT, W_FLOW, W_DEPTH, &
         & W_AREA], pumptypewords = [W_TYPE1, W_TYPE2, W_TYPE3, W_TYPE4, &
         & W_IDEAL], routemodelwords = [W_NONE, W_STEADY, W_KINWAVE, &
         & W_XKINWAVE, W_DYNWAVE], tempkeywords = [W_TIMESERIES, W_FILE, &
         & W_WINDSPEED, W_SNOWMELT, W_ADC]
   CHARACTER(KWL), DIMENSION(10) :: curvetypewords = [W_STORAGE, W_DIVERSION, W_TIDAL, W_RATING, &
         & W_CONTROLS, W_SHAPE, W_PUMP1, W_PUMP2, W_PUMP3, W_PUMP4]
   CHARACTER(KWL), DIMENSION(4) :: dividertypewords = [W_CUTOFF, W_TABULAR, W_WEIR, W_OVERFLOW], &
         & filemodewords = [W_NO, W_SCRATCH, W_USE, W_SAVE], &
         & nodetypewords = [W_JUNCTION, W_OUTFALL, W_STORAGE, W_DIVIDER], &
         & patterntypewords = [W_MONTHLY, W_DAILY, W_HOURLY, W_WEEKEND], &
         & snowmeltwords = [W_PLOWABLE, W_IMPERV, W_PERV, W_REMOVAL], &
         & washofftypewords = [W_NONE, W_EXP, W_RC, W_EMC], &
         & weirtypewords = [W_TRANSVERSE, W_SIDEFLOW, W_VNOTCH, &
         & W_TRAPEZOIDAL]
   CHARACTER(KWL), DIMENSION(7) :: evaptypewords = [W_CONSTANT, W_MONTHLY, W_TIMESERIES, &
         & W_TEMPERATURE, W_FILE, W_RECOVERY, W_DRYONLY], &
         & rulekeywords = [W_RULE, W_IF, W_AND, W_OR, W_THEN, W_ELSE, &
         & W_PRIORITY]
   CHARACTER(KWL), DIMENSION(6) :: filetypewords = [W_RAINFALL, W_RUNOFF, W_HOTSTART, W_RDII, &
         & W_INFLOWS, W_OUTFLOWS], flowunitwords = [W_CFS, W_GPM, W_MGD, &
         & W_CMS, W_LPS, W_MLD]
   CHARACTER(KWL), DIMENSION(2) :: forcemaineqnwords = [W_H_W, W_D_W], &
         & gagedatawords = [W_TIMESERIES, W_FILE], &
         & linkoffsetwords = [W_DEPTH, W_ELEVATION], &
         & noneallwords = [W_NONE, W_ALL], normalizerwords = [W_PER_AREA, &
         & W_PER_CURB], noyeswords = [W_NO, W_YES], offonwords = [W_OFF, &
         & W_ON], orificetypewords = [W_SIDE, W_BOTTOM], &
         & pondingunitswords = [W_PONDED_FEET, W_PONDED_METERS], &
         & rainunitswords = [W_INCHES, W_MMETER], &
         & relationwords = [W_TABULAR, W_FUNCTIONAL], &
         & treattypewords = [W_REMOVAL, W_CONCEN], &
         & volunitswords = [W_MGAL, W_MLTRS]
   CHARACTER(KWL), DIMENSION(3) :: inertdampingwords = [W_NONE, W_PARTIAL, W_FULL], &
         & infilmodelwords = [W_HORTON, W_GREEN_AMPT, W_CURVE_NUMEBR], &
         & loadunitswords = [W_LBS, W_KG, W_LOGN], &
         & normalflowwords = [W_SLOPE, W_FROUDE, W_BOTH], &
         & qualunitswords = [W_MGPERL, W_UGPERL, W_COUNTPERL], &
         & raintypewords = [W_INTENSITY, W_VOLUME, W_CUMULATIVE], &
         & transectkeywords = [W_NC, W_X1, W_GR], uhtypewords = [W_SHORT, &
         & W_MEDIUM, W_LONG]
   CHARACTER(KWL), DIMENSION(34) :: optionwords = [W_FLOW_UNITS, W_INFIL_MODEL, W_ROUTE_MODEL, &
         & W_START_DATE, W_START_TIME, W_END_DATE, W_END_TIME, &
         & W_REPORT_START_DATE, W_REPORT_START_TIME, W_SWEEP_START, &
         & W_SWEEP_END, W_START_DRY_DAYS, W_WET_STEP, W_DRY_STEP, &
         & W_ROUTE_STEP, W_REPORT_STEP, W_ALLOW_PONDING, W_INERT_DAMPING, &
         & W_SLOPE_WEIGHTING, W_VARIABLE_STEP, W_NORMAL_FLOW_LTD, &
         & W_LENGTHENING_STEP, W_MIN_SURFAREA, W_COMPATIBILITY, &
         & W_SKIP_STEADY_STATE, W_TEMPDIR, W_IGNORE_RAINFALL, &
         & W_FORCE_MAIN_EQN, W_LINK_OFFSETS, W_MIN_SLOPE, &
         & W_IGNORE_SNOWMELT, W_IGNORE_GWATER, W_IGNORE_ROUTING, &
         & W_IGNORE_QUALITY]
   CHARACTER(KWL), DIMENSION(8) :: reportwords = [W_INPUT, W_CONTINUITY, W_FLOWSTATS, W_CONTROLS, &
         & W_SUBCATCH, W_NODE, W_LINK, W_NODESTATS]
   CHARACTER(KWL), DIMENSION(51) :: sectwords = [WS_TITLE, WS_OPTION, WS_FILE, WS_RAINGAGE, &
         & WS_TEMP, WS_EVAP, WS_SUBCATCH, WS_SUBAREA, WS_INFIL, &
         & WS_AQUIFER, WS_GROUNDWATER, WS_SNOWMELT, WS_JUNCTION, &
         & WS_OUTFALL, WS_STORAGE, WS_DIVIDER, WS_CONDUIT, WS_PUMP, &
         & WS_ORIFICE, WS_WEIR, WS_OUTLET, WS_XSECTION, WS_TRANSECT, &
         & WS_LOSS, WS_CONTROL, WS_POLLUTANT, WS_LANDUSE, WS_BUILDUP, &
         & WS_WASHOFF, WS_COVERAGE, WS_INFLOW, WS_DWF, WS_PATTERN, &
         & WS_RDII, WS_UNITHYD, WS_LOADING, WS_TREATMENT, WS_CURVE, &
         & WS_TIMESERIES, WS_REPORT, WS_COORDINATE, WS_VERTICES, &
         & WS_POLYGON, WS_LABEL, WS_SYMBOL, WS_BACKDROP, WS_TAG, &
         & WS_PROFILE, WS_MAP, WS_LID_CONTROL, WS_LID_USAGE]
   CHARACTER(KWL), DIMENSION(25) :: xsecttypewords = [W_DUMMY, W_CIRCULAR, W_FILLED_CIRCULAR, &
         & W_RECT_CLOSED, W_RECT_OPEN, W_TRAPEZOIDAL, W_TRIANGULAR, &
         & W_PARABOLIC, W_POWERFUNC, W_RECT_TRIANG, W_RECT_ROUND, &
         & W_MOD_BASKET, W_HORIZELLIPSE, W_VERTELLIPSE, W_ARCH, &
         & W_EGGSHAPED, W_HORSESHOE, W_GOTHIC, W_CATENARY, &
         & W_SEMIELLIPTICAL, W_BASKETHANDLE, W_SEMICIRCULAR, W_IRREGULAR, &
         & W_CUSTOM, W_FORCE_MAIN]
   !
   ! End of declarations
   !
   !-----------------------------------------------------------------------------
   !   keywords.c
   !
   !   Project: EPA SWMM5
   !   Version: 5.0
   !   Date:    6/19/07   (Build 5.0.010)
   !            2/4/08    (Build 5.0.012)
   !            3/11/08   (Build 5.0.013)
   !            1/21/09   (Build 5.0.014)
   !            4/10/09   (Build 5.0.015)
   !            07/30/10  (Build 5.0.019)
   !   Author:  L. Rossman
   !
   !   Exportable keyword dictionary
   !
   !   NOTE: the keywords in each list must appear in same order used
   !         by its complementary enumerated variable in enums.h and
   !         must be terminated by NULL. The actual text of each keyword
   !         is defined in text.h.
   !-----------------------------------------------------------------------------

   !#include <stdlib.h>          ! need this to define NULL
   !Key Word Length

   !(5.0.019 - LR)
   !(5.0.010 - LR)
   ! !(5.0.016 - LR)
   ! !(5.0.016 - LR)
   !(5.0.019 - LR)
   !(5.0.010 - LR)
   ! !(5.0.010 - LR)
   ! !(5.0.014 - LR)
   ! !(5.0.014 - LR)
   !(5.0.014 - LR)
   !(5.0.010 - LR)
   !(5.0.012 - LR)
   !(5.0.010 - LR)
   ! !(5.0.010 - LR)
   !(5.0.013 - LR)
   ! !(5.0.010 - LR)
   !(5.0.010 - LR)
   ! !(5.0.019 - LR)

   !(5.0.019 - LR)
   !(5.0.012 - LR)
   ! !(5.0.012 - LR)
   !(5.0.012 - LR)
   ! !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.019 - LR)

END MODULE keywords !(5.0.015 - LR)
