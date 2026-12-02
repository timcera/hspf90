!include 'objects.f95'
MODULE globals
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE consts
   USE objects
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   !
   ! Local variable declarations
   !
   LOGICAL :: allowponding, ignoregwater, ignorequality, ignorerainfall, ignorerouting, &
         & ignoresnowmelt, skipsteadystate, slopeweighting
   TYPE(taquifer), ALLOCATABLE, DIMENSION(:) :: aquifer
   TYPE(tlink), ALLOCATABLE, TARGET, DIMENSION(:) :: arrlink
   INTEGER :: compatibility, drystep, errorcode, flowunits, forcemaineqn, inertdamping, &
         & infilmodel, kstar, linkoffsets, normalflowltd, nperiods, reportstep, routemodel, &
         & stepcount, sweepend, sweepstart, unitsystem, warningcode, wetstep
   TYPE(tconduit), ALLOCATABLE, DIMENSION(:) :: conduit
   REAL(KIND=REAL64) :: courantfactor, enddate, enddatetime, endtime, flowerror, gwatererror, &
         & lengtheningstep, minslope, minsurfarea, newroutingtime, newrunofftime, &
         & oldroutingtime, oldrunofftime, qualerror, reportstart, reportstartdate, &
         & reportstarttime, reporttime, routestep, runofferror, startdate, startdatetime, &
         & startdrydays, starttime, totalduration, vstar
   TYPE(ttable), ALLOCATABLE, DIMENSION(:) :: curve, tseries
   TYPE(tdivider), ALLOCATABLE, DIMENSION(:) :: divider
   TYPE(tevap) :: evap
   TYPE(tfile) :: fclimate, fhotstart1, fhotstart2, finflows, finp, fout, foutflows, frain, &
         & frdii, frpt, frunoff
   TYPE(tgage), ALLOCATABLE, DIMENSION(:) :: gage
   TYPE(tlanduse), ALLOCATABLE, DIMENSION(:) :: landuse
   CHARACTER(MAXMSG + 1) :: msg
   INTEGER, DIMENSION(MAX_LINK_TYPES) :: nlinks
   INTEGER, DIMENSION(MAX_NODE_TYPES) :: nnodes
   INTEGER, DIMENSION(MAX_OBJ_TYPES) :: nobjects
   TYPE(tnode), ALLOCATABLE, DIMENSION(:) :: node
   TYPE(torifice), ALLOCATABLE, DIMENSION(:) :: orifice
   TYPE(toutfall), ALLOCATABLE, DIMENSION(:) :: outfall
   TYPE(toutlet), ALLOCATABLE, DIMENSION(:) :: outlet
   TYPE(tpattern), ALLOCATABLE, DIMENSION(:) :: pattern
   TYPE(tpollut), ALLOCATABLE, DIMENSION(:) :: pollut
   TYPE(tpump), ALLOCATABLE, DIMENSION(:) :: pump
   TYPE(trptflags) :: rptflags
   TYPE(tshape), ALLOCATABLE, DIMENSION(:) :: shape
   TYPE(tsnow) :: snow
   TYPE(tsnowmelt), ALLOCATABLE, DIMENSION(:) :: snowmelt
   TYPE(tstorage), ALLOCATABLE, DIMENSION(:) :: storage
   TYPE(tsubcatch), ALLOCATABLE, DIMENSION(:) :: subcatch
   TYPE(ttemp) :: temp
   CHARACTER(MAXMSG + 1), DIMENSION(MAXTITLE) :: title
   CHARACTER(MAXFNAME + 1) :: tmpdir
   TYPE(ttransect), ALLOCATABLE, DIMENSION(:) :: transect
   TYPE(tunithyd), ALLOCATABLE, DIMENSION(:) :: unithyd
   TYPE(tweir), ALLOCATABLE, DIMENSION(:) :: weir
   TYPE(twind) :: wind
   PUBLIC :: AFDPERCFS, allowponding, ALLOW_PONDING, aquifer, arrlink, BASKETHANDLE, BIG, &
         & BMP_REMOVAL_LOAD, BOTH, BOTTOM_ORIFICE, BUILDUP_LOAD, CATENARY, CFS, CIRCULAR, &
         & CMDPERCFS, CMHPERCFS, CMS, CNinfil, compatibility, CONCEN, CONCEN_INFLOW, conduit, &
         & CONSTANT_EVAP, CONTROL, CONTROL_CURVE, courantfactor, CSTR, CUMULATIVE_RAINFALL, &
         & curve, CURVE_NUMBER, CUSTOM, CUTOFF_DIVIDER, DAILY_PATTERN, DEPOSITION_LOAD, &
         & DEPTH_OFFSET, DEPTH_TOL, DIVERSION_CURVE, divider, DN_CRITICAL, DN_DRY, &
         & DRY, DRYONLY, drystep, DRY_STEP, DRY_WEATHER_INFLOW, DUMMY, DW, D_W, &
         & EGGSHAPED, EKW, ELEV_OFFSET, EMC_WASHOFF, enddate, enddatetime, endtime, END_DATE, &
         & END_TIME, errorcode, evap, EVAPRATE, EXPON_BUILDUP, EXPON_WASHOFF, EXTERNAL_BUILDUP, &
         & EXTERNAL_INFLOW, E_ALL, E_AQUIFER, E_COMPATIBILITY, E_CONDUIT, E_COUNT, E_CURVE, &
         & E_DIVIDER, E_GAGE, E_LANDUSE, E_NODE, E_NONE, E_ORIFICE
   PUBLIC :: E_OUTFALL, E_OUTLET, E_POLLUT, E_PUMP, E_SHAPE, E_SNOWMELT, E_SUBCATCH, E_TRANSECT, &
         & E_TSERIES, E_UNITHYD, E_WEIR, fclimate, fhotstart1, fhotstart2, FILE_EVAP, FILE_TEMP, &
         & FILE_WIND, FILLED_CIRCULAR, finflows, finp, FIXED_OUTFALL, FLOW, flowerror, &
         & flowunits, FLOW_TOL, FLOW_UNITS, forcemaineqn, FORCE_MAIN, FORCE_MAIN_EQN, fout, &
         & foutflows, frain, frdii, FREE_OUTFALL, FROUDE, frpt, frunoff, FUDGE, FULL_DAMPING, &
         & gage, GAinfil, GOTHIC, GPM, GPMPERCFS, GRAVITY, GREEN_AMPT, GROUNDWATER_INFLOW, &
         & gwatererror, GWFLOW, HORIZ_ELLIPSE, HORSESHOE, HOrtinfil, HORTON, HOTSTART_FILE, &
         & HOURLY_PATTERN, H_W, IDEAL_PUMP, ignoregwater, ignorequality, ignorerainfall, &
         & ignorerouting, ignoresnowmelt, IGNORE_GWATER, IGNORE_RAINFALL, IGNORE_ROUTING, &
         & IGNORE_SNOWMELT, IMPERV0, IMPERV1, inertdamping, INERT_DAMPING, infilmodel, &
         & INFIL_LOAD, INFIL_MODEL, INFLOWS_FILE, IRREGULAR, JUNCTION, KPAPERPSI, kstar, KW, &
         & KWPERHP
   PUBLIC :: LANDAREA, landuse, LENGTH, lengtheningstep, LENGTHENING_STEP, LID, LINK, linkoffsets, &
         & LINK_CAPACITY, LINK_DEPTH, LINK_FLOW, LINK_FROUDE, LINK_OFFSETS, LINK_QUAL, &
         & LINK_VELOCITY, LPERFT3, LPMPERCFS, LPSPERCFS, M3PERFT3, MAGICNUMBER, MASS, &
         & MASS_INFLOW, MAXFILESIZE, MAXFNAME, MAXLINE, MAXMSG, MAXSTATES, MAXTOKS, &
         & MAX_FLOW_CLASSES, MAX_LINK_RESULTS, MAX_LINK_TYPES, MAX_NODE_RESULTS, &
         & MAX_NUM_POLLUTANTS, MAX_OBJ_TYPES, MAX_SUBCATCH_RESULTS, MAX_SYS_RESULTS, MG, MGD, &
         & MGDPERCFS, minslope, minsurfarea, MIN_EXCESS_DEPTH, MIN_RUNOFF, MIN_RUNOFF_FLOW, &
         & MIN_SLOPE, MIN_SURFAREA, MIN_TOTAL_DEPTH, MIN_WQ_DEPTH, MIN_WQ_FLOW, MISSING, MLD, &
         & MLDPERCFS, MMPERINCH, MODIFIED, MOD_BASKET, MONTHLY_EVAP, MONTHLY_PATTERN, &
         & MONTHLY_WIND, MPERFT, MSECPERDAY, msg, NA, newroutingtime, newrunofftime, nlinks, &
         & nnodes, NO, nobjects, node, NODE_DEPTH, NODE_HEAD, NODE_INFLOW, NODE_LATFLOW, &
         & NODE_OVERFLOW, NODE_QUAL, NODE_VOLUME, NORMAL, normalflowltd, NORMAL_OUTFALL, &
         & NO_BUILDUP
   PUBLIC :: NO_DAMPING, NO_FILE, NO_ROUTING, NO_TEMP, NO_WASHOFF, nperiods, N_SHAPE_TBL, &
         & N_TRANSECT_TBL, oldroutingtime, oldrunofftime, orifice, outfall, OUTFLOWS_FILE, &
         & outlet, OVERFLOW_DIVIDER, PARABOLIC, PARTIAL_DAMPING, pattern, PERV, PER_AREA, &
         & PER_CURB, PHI, PI, PLUG, pollut, POWERFUNC, POWER_BUILDUP, PSIPERFT, pump, &
         & PUMP1_CURVE, PUMP2_CURVE, PUMP3_CURVE, PUMP4_CURVE, P_TINY, qualerror, RAINDEPTH, &
         & RAINFALL, RAINFALL_FILE, RAINFALL_INTENSITY, RAINFALL_VOLUME, RAIN_FILE, &
         & RAIN_TSERIES, RATING_CURVE, RATING_WASHOFF, RDII_FILE, RDII_INFLOW, RECOVERY, &
         & RECT_CLOSED, RECT_OPEN, RECT_ROUND, RECT_TRIANG, REMOVAL, reportstart, &
         & reportstartdate, reportstarttime, reportstep, reporttime, REPORT_START_DATE, &
         & REPORT_START_TIME, REPORT_STEP, routemodel, routestep, ROUTE_MODEL, ROUTE_STEP, &
         & rptflags, runofferror, RUNOFF_FILE, RUNOFF_LOAD, SATUR_BUILDUP, SAVE_FILE, &
         & SCRATCH_FILE, SECPERDAY, SEMICIRCULAR, SEMIELLIPTICAL, SF, shape, SI, SIDEFLOW_WEIR, &
         & SIDE_ORIFICE, SI_GRAVITY
   PUBLIC :: skipsteadystate, SKIP_STEADY_STATE, SLOPE, slopeweighting, SLOPE_WEIGHTING, snow, &
         & snowmelt, SOME, startdate, startdatetime, startdrydays, starttime, START_DATE, &
         & START_TIME, stepcount, storage, STORAGE_CURVE, subcatch, SUBCATCH_GW_FLOW, &
         & SUBCATCH_LOSSES, SUBCATCH_RAINFALL, SUBCATCH_RUNOFF, SUBCATCH_SNOWDEPTH, &
         & SUBCATCH_WASHOFF, SUBCRITICAL, SUPCRITICAL, sweepend, SWEEPING_LOAD, sweepstart, &
         & SWEEP_END, SWEEP_START, SWMM3, SWMM4, SWMM5, SYS_DWFLOW, SYS_EVAPORATION, SYS_EXFLOW, &
         & SYS_FLOODING, SYS_GWFLOW, SYS_IIFLOW, SYS_INFLOW, SYS_LOSSES, SYS_OUTFLOW, &
         & SYS_RAINFALL, SYS_RUNOFF, SYS_SNOWDEPTH, SYS_STORAGE, SYS_TEMPERATURE, S_AQUIFER, &
         & S_BACKDROP, S_BUILDUP, S_CONDUIT, S_CONTROL, S_COORDINATE, S_COVERAGE, S_CURVE, &
         & S_DIVIDER, S_DWF, S_EVAP, S_FILE, S_GROUNDWATER, S_INFIL, S_INFLOW, S_JUNCTION, &
         & S_LABEL, S_LANDUSE, S_LID_CONTROL, S_LID_USAGE, S_LOADING, S_LOSSES, S_MAP, S_OPTION, &
         & S_ORIFICE, S_OUTFALL, S_OUTLET, S_PATTERN, S_POLLUTANT, S_POLYGON, S_PROFILE, S_PUMP
   PUBLIC :: S_RAINGAGE, S_RDII, S_REPORT, S_SNOWMELT, S_STORAGE, S_SUBAREA, S_SUBCATCH, S_SYMBOL, &
         & S_TAG, S_TEMP, S_TIMESERIES, S_TITLE, S_TRANSECT, S_TREATMENT, S_UNITHYD, S_VERTICES, &
         & S_WASHOFF, S_WEIR, S_XSECTION, TABULAR, TABULAR_DIVIDER, taquifer, tbuildup, &
         & tconduit, tcurvenum, tdivider, tdwfinflow, temp, TEMPDIR, TEMPERATURE, &
         & TEMPERATURE_EVAP, tevap, textinflow, tfile, tgage, tgrnampt, tgroundwater, &
         & tgwatertotals, thorton, TIDAL_CURVE, TIDAL_OUTFALL, TIMEPATTERN, TIMESERIES_EVAP, &
         & TIMESERIES_OUTFALL, title, tlandfactor, tlanduse, tlink, tlinkstats, tloadingtotals, &
         & tmaxstats, tmpdir, tnode, tnodestats, torifice, totalduration, toutfall, &
         & toutfallstats, toutlet, TO_IMPERV, TO_OUTLET, TO_PERV, tpattern, tpollut, tpump, &
         & tpumpstats, trainstats, transect, TRANSVERSE_WEIR, TRAPEZOIDAL, TRAPEZOIDAL_WEIR, &
         & trdiiinflow, TRIANGULAR, troutingtotals, trptfield, trptflags, trunofftotals, &
         & tseries, TSERIES_TEMP, tshape
   PUBLIC :: tsnow, tsnowmelt, tsnowpack, tstorage, tstoragestats, tsubarea, tsubcatch, &
         & tsubcatchstats, tsysstats, ttable, ttableentry, ttemp, ttransect, ttreatment, &
         & tunithyd, twashoff, tweir, twind, txsect, TYPE1_PUMP, TYPE2_PUMP, TYPE3_PUMP, &
         & TYPE4_PUMP, UG, unithyd, unitsystem, UP_CRITICAL, UP_DRY, US, USE_FILE, &
         & VARIABLE_STEP, VERSION, VERT_ELLIPSE, VNOTCH_WEIR, VOLUME, VOLUME_TOL, vstar, &
         & warningcode, WEEKEND_PATTERN, weir, WEIR_DIVIDER, wetstep, WET_STEP, wind, WINDSPEED, &
         & YES, ZERO
   !
   ! End of declarations
   !
   !-----------------------------------------------------------------------------
   !   globals.h
   !
   !   Project: EPA SWMM5
   !   Version: 5.0
   !   Date:    6/19/07   (Build 5.0.010)
   !            2/4/08    (Build 5.0.012)
   !            1/21/09   (Build 5.0.014)
   !            07/30/10  (Build 5.0.019)
   !   Author:  L. Rossman
   !
   !   Global Variables
   !-----------------------------------------------------------------------------

   !private MAXFNAME,MAXMSG, MAXTITLE,MAX_NODE_TYPES,MAX_LINK_TYPES,MAX_OBJ_TYPES
   !integer, parameter :: MAXFNAME = 259            ! Max. # characters in file name
   !integer, parameter :: MAXMSG = 1024           ! Max. # characters in message text
   !integer, parameter :: MAXTITLE = 3              ! Max. # title lines
   !integer(kind=K2), parameter :: MAX_NODE_TYPES = 4
   !integer(kind=K2), parameter :: MAX_LINK_TYPES = 5
   !integer(kind=K2), parameter :: MAX_OBJ_TYPES = 17  !(5.0.019 - LR)

   ! Input file
   ! Output file
   ! Report file
   ! Climate file
   ! Rainfall file
   ! Runoff file
   ! RDII inflow file
   ! Hotstart input file
   ! Hotstart output file
   ! Inflows routing file

   !EXTERN long
   ! Outflows routing file
   ! Number of reporting periods

   !EXTERN char
   ! Number of routing steps used
   ! Text of output message
   ! Project title

   ! Temporary file directory

   ! Reporting options
   ! Number of each object type
   ! Number of each node sub-type
   ! Number of each link sub-type
   ! Unit system
   ! Flow units
   ! Infiltration method
   ! Flow routing method
   ! Flow equation for force mains   !(5.0.010 - LR)
   ! Link offset convention          !(5.0.012 - LR)
   ! Allow water to pond at nodes
   ! Degree of inertial damping
   ! Normal flow limited
   ! Use slope weighting
   ! SWMM 5/3/4 compatibility
   ! Skip over steady state periods
   ! Ignore rainfall/runoff
   ! Ignore snowmelt                 !(5.0.014 - LR)
   ! Ignore groundwater              !(5.0.014 - LR)
   ! Ignore flow routing             !(5.0.014 - LR)
   ! Ignore water quality            !(5.0.014 - LR)
   ! Error code number
   ! Warning code number
   ! Runoff wet time step (sec)
   ! Runoff dry time step (sec)
   ! Reporting time step (sec)
   ! Day of year when sweeping starts

   ! Day of year when sweeping ends
   ! Routing time step (sec)
   ! Time step for lengthening (sec)
   ! Antecedent dry days
   ! Courant time step factor
   ! Minimum nodal surface area
   ! Minimum conduit slope
   ! Runoff continuity error
   ! Groundwater continuity error
   ! Flow routing error

   !EXTERN DateTime !TODO: need to deal with this DateTime with HSPF's
   ! Quality routing error
   ! Starting date
   ! Starting time
   ! Starting Date+Time
   ! Ending date
   ! Ending time
   ! Ending Date+Time
   ! Report start date
   ! Report start time
   !
   ! Report start Date+Time
   ! Current reporting time (msec)
   ! Previous runoff time (msec)
   ! Current runoff time (msec)
   ! Previous routing time (msec)
   ! Current routing time (msec)

   ! Simulation duration (msec)
   ! Temperature data
   ! Evaporation data
   ! Wind speed data

   ! Snow melt data
   ! Array of snow melt objects
   ! Array of rain gages
   ! Array of subcatchments
   ! Array of groundwater aquifers
   ! Array of unit hydrographs
   ! Array of nodes
   ! Array of outfall nodes
   ! Array of divider nodes
   ! Array of storage nodes
   ! Array of links
   ! Array of conduit links
   ! Array of pump links
   ! Array of orifice links
   ! Array of weir links
   ! Array of outlet device links
   ! Array of pollutants
   ! Array of landuses
   ! Array of time patterns
   ! Array of curve tables
   ! Array of time series tables
   ! Array of transect data

   !EXTERN THorton*   HortInfil;              ! Horton infiltration data        !(5.0.019 - LR)
   !EXTERN TGrnAmpt*  GAInfil;                ! Green-Ampt infiltration data    !(5.0.019 - LR)
   !EXTERN TCurveNum* CNInfil;                ! Curve No. infiltration data     !(5.0.019 - LR)

   !-----------------------------------------------------------------------------
   !  Shared variables used only in node.f95
   !-----------------------------------------------------------------------------
   ! Array of custom conduit shapes  !(5.0.010 - LR)
   ! storage unit index

END MODULE globals ! storage unit volume (ft3)
