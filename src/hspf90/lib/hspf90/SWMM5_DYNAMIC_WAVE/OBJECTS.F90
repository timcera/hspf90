!include 'consts.f95'
!include 'enums.f95'
MODULE objects
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT16, &
         INT32, &
         INT8, &
         REAL64
   !  --------------------------------------------------
   !  Silverfrost FTN95 for Microsoft Visual Studio
   !  Free Format FTN95 Source File
   !  --------------------------------------------------
   !-----------------------------------------------------------------------------
   !   objects.h
   !
   !   Project: EPA SWMM5
   !   Version: 5.0
   !   Date:    6/19/07   (Build 5.0.010)
   !            2/4/08    (Build 5.0.012)
   !            3/11/08   (Build 5.0.013)
   !            1/21/09   (Build 5.0.014)
   !            4/10/09   (Build 5.0.015)
   !            10/7/09   (Build 5.0.017)
   !            11/18/09  (Build 5.0.018)
   !            07/30/10  (Build 5.0.019)
   !            04/20/11  (Build 5.0.022)
   !   Author:  L. Rossman (EPA)
   !            R. Dickinson (CDM)
   !
   !   Definitions of data structures.
   !
   !   Most SWMM 5 "objects" are represented as C data structures.
   !
   !   NOTE: the units shown next to each structure's properties are SWMM's
   !         internal units and may be different than the units required
   !         for the property as it appears in the input file.
   !
   !   NOTE: in many structure definitions, a blank line separates the set of
   !         input properties from the set of computed output properties.
   ! ISSUES
   ! -DateTime data type replacement, it is just a double number
   ! -Array in a derived type must be fixed size !TODO: dim fixed
   ! -commented out the use of MathExpr and TGrnAmpt type
   !-----------------------------------------------------------------------------

   !#include "mathexpr.h"
   !#include "infil.h"
   USE consts
   USE enums
   USE infil
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: N_TRANSECT_TBL = 51, N_SHAPE_TBL = 51
   !
   ! Derived Type definitions
   !
   TYPE tfile
      CHARACTER(LEN=MAXFNAME + 1) :: name
      INTEGER(KIND=INT8) :: mode
      INTEGER(KIND=INT8) :: state
      INTEGER(KIND=INT16) :: filehandle
   END TYPE tfile
   TYPE ttableentry
      REAL(KIND=REAL64) :: x
      REAL(KIND=REAL64) :: y
      TYPE(ttableentry), POINTER :: next
   END TYPE ttableentry
   TYPE ttable
      CHARACTER(LEN=20) :: id
      INTEGER(KIND=INT16) :: curvetype
      INTEGER(KIND=INT16) :: refersto
      REAL(KIND=REAL64) :: dxmin
      REAL(KIND=REAL64) :: lastdate
      REAL(KIND=REAL64) :: x1, x2
      REAL(KIND=REAL64) :: y1, y2
      TYPE(ttableentry) :: firstentry
      TYPE(ttableentry) :: lastentry
      TYPE(ttableentry) :: thisentry
      TYPE(tfile) :: extfile
   END TYPE ttable
   TYPE tgage
      CHARACTER(LEN=20) :: id
      INTEGER(KIND=INT16) :: datasource
      INTEGER(KIND=INT16) :: tseries
      CHARACTER(LEN=MAXFNAME + 1) :: fname
      CHARACTER(LEN=MAXMSG + 1) :: staid
      REAL(KIND=REAL64) :: startfiledate
      REAL(KIND=REAL64) :: endfiledate
      INTEGER(KIND=INT16) :: raintype
      INTEGER(KIND=INT16) :: raininterval
      INTEGER(KIND=INT16) :: rainunits
      REAL(KIND=REAL64) :: snowfactor
      INTEGER(KIND=INT32) :: startfilepos
      INTEGER(KIND=INT32) :: endfilepos
      INTEGER(KIND=INT32) :: currentfilepos
      REAL(KIND=REAL64) :: rainaccum
      REAL(KIND=REAL64) :: unitsfactor
      REAL(KIND=REAL64) :: startdate
      REAL(KIND=REAL64) :: enddate
      REAL(KIND=REAL64) :: nextdate
      REAL(KIND=REAL64) :: RAINFALL
      REAL(KIND=REAL64) :: nextrainfall
      REAL(KIND=REAL64) :: reportrainfall
      INTEGER(KIND=INT16) :: cogage
      LOGICAL(KIND=INT8) :: isused
      LOGICAL(KIND=INT8) :: iscurrent
   END TYPE tgage
   TYPE ttemp
      INTEGER(KIND=INT16) :: datasource
      INTEGER(KIND=INT16) :: tseries
      REAL(KIND=REAL64) :: filestartdate
      REAL(KIND=REAL64) :: elev
      REAL(KIND=REAL64) :: anglat
      REAL(KIND=REAL64) :: dtlong
      REAL(KIND=REAL64) :: ta
      REAL(KIND=REAL64) :: tmax
      REAL(KIND=REAL64) :: ea
      REAL(KIND=REAL64) :: gamma
      REAL(KIND=REAL64) :: tananglat
   END TYPE ttemp
   TYPE twind
      INTEGER(KIND=INT16) :: datatype
      REAL(KIND=REAL64), DIMENSION(12) :: aws
      REAL(KIND=REAL64) :: ws
   END TYPE twind
   TYPE tsnow
      REAL(KIND=REAL64) :: snotmp
      REAL(KIND=REAL64) :: tipm
      REAL(KIND=REAL64) :: rnm
      REAL(KIND=REAL64), DIMENSION(2, 10) :: adc
      REAL(KIND=REAL64) :: season
      REAL(KIND=REAL64) :: removed
   END TYPE tsnow
   TYPE tevap
      INTEGER(KIND=INT16) :: datatype
      INTEGER(KIND=INT16) :: tseries
      REAL(KIND=REAL64), DIMENSION(12) :: monthlyevap
      REAL(KIND=REAL64), DIMENSION(12) :: pancoeff
      INTEGER(KIND=INT16) :: recoverypattern
      LOGICAL(KIND=INT8) :: DRYONLY
      REAL(KIND=REAL64) :: rate
      REAL(KIND=REAL64) :: recoveryfactor
   END TYPE tevap
   TYPE taquifer
      CHARACTER(LEN=20) :: id
      REAL(KIND=REAL64) :: porosity
      REAL(KIND=REAL64) :: wiltingpoint
      REAL(KIND=REAL64) :: fieldcapacity
      REAL(KIND=REAL64) :: conductivity
      REAL(KIND=REAL64) :: conductslope
      REAL(KIND=REAL64) :: tensionslope
      REAL(KIND=REAL64) :: upperevapfrac
      REAL(KIND=REAL64) :: lowerevapdepth
      REAL(KIND=REAL64) :: lowerlosscoeff
      REAL(KIND=REAL64) :: bottomelev
      REAL(KIND=REAL64) :: watertableelev
      REAL(KIND=REAL64) :: uppermoisture
   END TYPE taquifer
   TYPE tgroundwater
      INTEGER(KIND=INT16) :: aquifer
      INTEGER(KIND=INT16) :: node
      REAL(KIND=REAL64) :: surfelev
      REAL(KIND=REAL64) :: a1, b1
      REAL(KIND=REAL64) :: a2, b2
      REAL(KIND=REAL64) :: a3
      REAL(KIND=REAL64) :: fixeddepth
      REAL(KIND=REAL64) :: nodeelev
      REAL(KIND=REAL64) :: theta
      REAL(KIND=REAL64) :: lowerdepth
      REAL(KIND=REAL64) :: oldflow
      REAL(KIND=REAL64) :: newflow
      REAL(KIND=REAL64) :: maxinfilvol
   END TYPE tgroundwater
   TYPE tsnowmelt
      CHARACTER(LEN=20) :: id
      REAL(KIND=REAL64) :: snn
      REAL(KIND=REAL64), DIMENSION(3) :: SI
      REAL(KIND=REAL64), DIMENSION(3) :: dhmin
      REAL(KIND=REAL64), DIMENSION(3) :: dhmax
      REAL(KIND=REAL64), DIMENSION(3) :: tbase
      REAL(KIND=REAL64), DIMENSION(3) :: fwfrac
      REAL(KIND=REAL64), DIMENSION(3) :: wsnow
      REAL(KIND=REAL64), DIMENSION(3) :: fwnow
      REAL(KIND=REAL64) :: weplow
      REAL(KIND=REAL64), DIMENSION(5) :: sfrac
      INTEGER(KIND=INT16) :: tosubcatch
      REAL(KIND=REAL64), DIMENSION(3) :: dhm
   END TYPE tsnowmelt
   TYPE tsnowpack
      INTEGER(KIND=INT16) :: snowmeltindex
      REAL(KIND=REAL64), DIMENSION(3) :: farea
      REAL(KIND=REAL64), DIMENSION(3) :: wsnow
      REAL(KIND=REAL64), DIMENSION(3) :: fw
      REAL(KIND=REAL64), DIMENSION(3) :: coldc
      REAL(KIND=REAL64), DIMENSION(3) :: ati
      REAL(KIND=REAL64), DIMENSION(3) :: sba
      REAL(KIND=REAL64), DIMENSION(3) :: awe
      REAL(KIND=REAL64), DIMENSION(3) :: sbws
      REAL(KIND=REAL64), DIMENSION(3) :: imelt
   END TYPE tsnowpack
   TYPE tsubarea
      INTEGER(KIND=INT16) :: routeto
      REAL(KIND=REAL64) :: foutlet
      REAL(KIND=REAL64) :: n
      REAL(KIND=REAL64) :: farea
      REAL(KIND=REAL64) :: dstore
      REAL(KIND=REAL64) :: alpha
      REAL(KIND=REAL64) :: inflow
      REAL(KIND=REAL64) :: runoff
      REAL(KIND=REAL64) :: depth
   END TYPE tsubarea
   TYPE tlandfactor
      REAL(KIND=REAL64) :: fraction
      REAL(KIND=REAL64), DIMENSION(12) :: buildup
      REAL(KIND=REAL64) :: lastswept
   END TYPE tlandfactor
   TYPE tsubcatch
      CHARACTER(LEN=20) :: id
      LOGICAL :: rptflag
      INTEGER(KIND=INT16) :: gage
      INTEGER(KIND=INT16) :: outnode
      INTEGER(KIND=INT16) :: outsubcatch
      INTEGER(KIND=INT16) :: infil
      TYPE(tsubarea), DIMENSION(3) :: subarea
      REAL(KIND=REAL64) :: width
      REAL(KIND=REAL64) :: area
      REAL(KIND=REAL64) :: fracimperv
      REAL(KIND=REAL64) :: SLOPE
      REAL(KIND=REAL64) :: curblength
      REAL(KIND=REAL64), DIMENSION(MAX_NUM_POLLUTANTS) :: initbuildup
      TYPE(tlandfactor), DIMENSION(12) :: landfactor
      TYPE(tgroundwater), DIMENSION(12) :: groundwater
      TYPE(tsnowpack), DIMENSION(12) :: snowpack
      REAL(KIND=REAL64) :: lidarea
      REAL(KIND=REAL64) :: RAINFALL
      REAL(KIND=REAL64) :: losses
      REAL(KIND=REAL64) :: runon
      REAL(KIND=REAL64) :: oldrunoff
      REAL(KIND=REAL64) :: newrunoff
      REAL(KIND=REAL64) :: oldsnowdepth
      REAL(KIND=REAL64) :: newsnowdepth
      REAL(KIND=REAL64), DIMENSION(MAX_NUM_POLLUTANTS) :: oldqual
      REAL(KIND=REAL64), DIMENSION(MAX_NUM_POLLUTANTS) :: newqual
      REAL(KIND=REAL64), DIMENSION(MAX_NUM_POLLUTANTS) :: pondedqual
      REAL(KIND=REAL64), DIMENSION(MAX_NUM_POLLUTANTS) :: totalload
   END TYPE tsubcatch
   TYPE tpattern
      CHARACTER(LEN=20) :: id
      INTEGER(KIND=INT16) :: datatype
      INTEGER(KIND=INT16) :: count
      REAL(KIND=REAL64), DIMENSION(24) :: factor
   END TYPE tpattern
   TYPE textinflow
      INTEGER(KIND=INT16) :: param
      INTEGER(KIND=INT16) :: datatype
      INTEGER(KIND=INT16) :: tseries
      INTEGER(KIND=INT16) :: basepat
      REAL(KIND=REAL64) :: cfactor
      REAL(KIND=REAL64) :: baseline
      REAL(KIND=REAL64) :: sfactor
      TYPE(textinflow), POINTER :: next
   END TYPE textinflow
   TYPE tdwfinflow
      INTEGER(KIND=INT16) :: param
      REAL(KIND=REAL64) :: avgvalue
      INTEGER(KIND=INT16), DIMENSION(4) :: patterns
      TYPE(tdwfinflow), POINTER :: next
   END TYPE tdwfinflow
   TYPE trdiiinflow
      INTEGER(KIND=INT16) :: unithyd
      REAL(KIND=REAL64) :: area
   END TYPE trdiiinflow
   TYPE tunithyd
      CHARACTER(LEN=20) :: id
      INTEGER(KIND=INT16) :: raingage
      REAL(KIND=REAL64), DIMENSION(12, 3) :: iamax
      REAL(KIND=REAL64), DIMENSION(12, 3) :: iarecov
      REAL(KIND=REAL64), DIMENSION(12, 3) :: iainit
      REAL(KIND=REAL64), DIMENSION(12, 3) :: r
      INTEGER(KIND=INT32), DIMENSION(12, 3) :: tbase
      INTEGER(KIND=INT32), DIMENSION(12, 3) :: tpeak
   END TYPE tunithyd
   TYPE ttreatment
      INTEGER(KIND=INT16) :: treattype
   END TYPE ttreatment
   TYPE tnode
      CHARACTER(LEN=20) :: id
      INTEGER(KIND=INT8) :: datatype
      INTEGER(KIND=INT16) :: subindex
      LOGICAL(KIND=INT8) :: rptflag
      REAL(KIND=REAL64) :: invertelev
      REAL(KIND=REAL64) :: initdepth
      REAL(KIND=REAL64) :: qualinit
      REAL(KIND=REAL64) :: fulldepth
      REAL(KIND=REAL64) :: surdepth
      REAL(KIND=REAL64) :: pondedarea
      TYPE(textinflow), POINTER :: extinflow
      TYPE(tdwfinflow), POINTER :: dwfinflow
      TYPE(trdiiinflow), POINTER :: rdiiinflow
      TYPE(ttreatment), POINTER :: treatment
      INTEGER(KIND=INT16) :: degree
      LOGICAL(KIND=INT8) :: updated
      REAL(KIND=REAL64) :: crownelev
      REAL(KIND=REAL64) :: inflow
      REAL(KIND=REAL64) :: outflow
      REAL(KIND=REAL64) :: oldvolume
      REAL(KIND=REAL64) :: newvolume
      REAL(KIND=REAL64) :: fullvolume
      REAL(KIND=REAL64) :: overflow
      REAL(KIND=REAL64) :: olddepth
      REAL(KIND=REAL64) :: newdepth
      REAL(KIND=REAL64) :: oldlatflow
      REAL(KIND=REAL64) :: newlatflow
      REAL(KIND=REAL64), DIMENSION(MAX_NUM_POLLUTANTS) :: oldqual
      REAL(KIND=REAL64), DIMENSION(MAX_NUM_POLLUTANTS) :: newqual
      REAL(KIND=REAL64) :: oldflowinflow
      REAL(KIND=REAL64) :: oldnetinflow
   END TYPE tnode
   TYPE toutfall
      INTEGER(KIND=INT16) :: datatype
      LOGICAL(KIND=INT8) :: hasflapgate
      REAL(KIND=REAL64) :: fixedstage
      INTEGER(KIND=INT16) :: tidecurve
      INTEGER(KIND=INT16) :: stageseries
   END TYPE toutfall
   TYPE tstorage
      REAL(KIND=REAL64) :: fevap
      REAL(KIND=REAL64) :: aconst
      REAL(KIND=REAL64) :: acoeff
      REAL(KIND=REAL64) :: aexpon
      INTEGER(KIND=INT16) :: acurve
      TYPE(tgrnampt) :: infil
      REAL(KIND=REAL64) :: hrt
      REAL(KIND=REAL64) :: evaploss
      REAL(KIND=REAL64) :: losses
   END TYPE tstorage
   TYPE tdivider
      INTEGER(KIND=INT16) :: LINK
      INTEGER(KIND=INT16) :: datatype
      REAL(KIND=REAL64) :: qmin
      REAL(KIND=REAL64) :: qmax
      REAL(KIND=REAL64) :: dhmax
      REAL(KIND=REAL64) :: cweir
      INTEGER(KIND=INT16) :: flowcurve
   END TYPE tdivider
   TYPE txsect
      INTEGER(KIND=INT8) :: datatype
      INTEGER(KIND=INT16) :: culvertcode
      INTEGER(KIND=INT16) :: transect
      REAL(KIND=REAL64) :: yfull
      REAL(KIND=REAL64) :: wmax
      REAL(KIND=REAL64) :: afull
      REAL(KIND=REAL64) :: rfull
      REAL(KIND=REAL64) :: sfull
      REAL(KIND=REAL64) :: smax
      REAL(KIND=REAL64) :: ybot
      REAL(KIND=REAL64) :: abot
      REAL(KIND=REAL64) :: sbot
      REAL(KIND=REAL64) :: rbot
   END TYPE txsect
   TYPE ttransect
      CHARACTER(LEN=20) :: id
      REAL(KIND=REAL64) :: yfull
      REAL(KIND=REAL64) :: afull
      REAL(KIND=REAL64) :: rfull
      REAL(KIND=REAL64) :: wmax
      REAL(KIND=REAL64) :: smax
      REAL(KIND=REAL64) :: amax
      REAL(KIND=REAL64) :: lengthfactor
      REAL(KIND=REAL64) :: roughness
      REAL(KIND=REAL64), DIMENSION(N_TRANSECT_TBL) :: areatbl
      REAL(KIND=REAL64), DIMENSION(N_TRANSECT_TBL) :: hradtbl
      REAL(KIND=REAL64), DIMENSION(N_TRANSECT_TBL) :: widthtbl
      INTEGER(KIND=INT16) :: ntbl
   END TYPE ttransect
   TYPE tshape
      INTEGER(KIND=INT16) :: curve
      INTEGER(KIND=INT16) :: ntbl
      REAL(KIND=REAL64) :: afull
      REAL(KIND=REAL64) :: rfull
      REAL(KIND=REAL64) :: wmax
      REAL(KIND=REAL64) :: smax
      REAL(KIND=REAL64) :: amax
      REAL(KIND=REAL64), DIMENSION(N_SHAPE_TBL) :: areatbl
      REAL(KIND=REAL64), DIMENSION(N_SHAPE_TBL) :: hradtbl
      REAL(KIND=REAL64), DIMENSION(N_SHAPE_TBL) :: widthtbl
   END TYPE tshape
   TYPE tlink
      CHARACTER(LEN=20) :: id
      INTEGER(KIND=INT16) :: datatype
      INTEGER(KIND=INT16) :: subindex
      LOGICAL(KIND=INT8) :: rptflag
      INTEGER(KIND=INT16) :: node1
      INTEGER(KIND=INT16) :: node2
      REAL(KIND=REAL64) :: offset1
      REAL(KIND=REAL64) :: offset2
      TYPE(txsect) :: xsect
      REAL(KIND=REAL64) :: q0
      REAL(KIND=REAL64) :: qualinit
      REAL(KIND=REAL64) :: qlimit
      REAL(KIND=REAL64) :: clossinlet
      REAL(KIND=REAL64) :: clossoutlet
      REAL(KIND=REAL64) :: clossavg
      LOGICAL(KIND=INT8) :: hasflapgate
      REAL(KIND=REAL64) :: oldflow
      REAL(KIND=REAL64) :: newflow
      REAL(KIND=REAL64) :: olddepth
      REAL(KIND=REAL64) :: newdepth
      REAL(KIND=REAL64) :: oldvolume
      REAL(KIND=REAL64) :: newvolume
      REAL(KIND=REAL64) :: qfull
      REAL(KIND=REAL64) :: setting
      REAL(KIND=REAL64) :: targetsetting
      REAL(KIND=REAL64) :: FROUDE
      REAL(KIND=REAL64), DIMENSION(MAX_NUM_POLLUTANTS) :: oldqual
      REAL(KIND=REAL64), DIMENSION(MAX_NUM_POLLUTANTS) :: newqual
      INTEGER(KIND=INT16) :: flowclass
      REAL(KIND=REAL64) :: dqdh
      INTEGER(KIND=INT16) :: direction
      LOGICAL :: isclosed
   END TYPE tlink
   TYPE tconduit
      REAL(KIND=REAL64) :: clength
      REAL(KIND=REAL64) :: roughness
      INTEGER(KIND=INT16) :: barrels
      REAL(KIND=REAL64) :: modlength
      REAL(KIND=REAL64) :: roughfactor
      REAL(KIND=REAL64) :: SLOPE
      REAL(KIND=REAL64) :: beta
      REAL(KIND=REAL64) :: qmax
      REAL(KIND=REAL64) :: a1, a2
      REAL(KIND=REAL64) :: q1, q2
      REAL(KIND=REAL64) :: q1old, q2old
      LOGICAL(KIND=INT8) :: capacitylimited
      LOGICAL(KIND=INT8) :: supercritical
      LOGICAL(KIND=INT8) :: haslosses
   END TYPE tconduit
   TYPE tpump
      INTEGER(KIND=INT16) :: datatype
      INTEGER(KIND=INT16) :: pumpcurve
      REAL(KIND=REAL64) :: initsetting
      REAL(KIND=REAL64) :: yon
      REAL(KIND=REAL64) :: yoff
      REAL(KIND=REAL64) :: xmin
      REAL(KIND=REAL64) :: xmax
   END TYPE tpump
   TYPE torifice
      INTEGER(KIND=INT16) :: datatype
      INTEGER(KIND=INT16) :: shape
      REAL(KIND=REAL64) :: cdisch
      REAL(KIND=REAL64) :: orate
      REAL(KIND=REAL64) :: corif
      REAL(KIND=REAL64) :: hcrit
      REAL(KIND=REAL64) :: cweir
      REAL(KIND=REAL64) :: LENGTH
      REAL(KIND=REAL64) :: surfarea
   END TYPE torifice
   TYPE tweir
      INTEGER(KIND=INT16) :: datatype
      INTEGER(KIND=INT16) :: shape
      REAL(KIND=REAL64) :: cdisch1
      REAL(KIND=REAL64) :: cdisch2
      REAL(KIND=REAL64) :: endcon
      REAL(KIND=REAL64) :: csurcharge
      REAL(KIND=REAL64) :: LENGTH
      REAL(KIND=REAL64) :: SLOPE
      REAL(KIND=REAL64) :: surfarea
   END TYPE tweir
   TYPE toutlet
      REAL(KIND=REAL64) :: qcoeff
      REAL(KIND=REAL64) :: qexpon
      INTEGER(KIND=INT16) :: qcurve
      INTEGER(KIND=INT16) :: curvetype
   END TYPE toutlet
   TYPE tpollut
      CHARACTER(LEN=20) :: id
      INTEGER(KIND=INT16) :: units
      REAL(KIND=REAL64) :: mcf
      REAL(KIND=REAL64) :: dwfconcen
      REAL(KIND=REAL64) :: pptconcen
      REAL(KIND=REAL64) :: gwconcen
      REAL(KIND=REAL64) :: rdiiconcen
      REAL(KIND=REAL64) :: kdecay
      INTEGER(KIND=INT16) :: copollut
      REAL(KIND=REAL64) :: cofraction
      LOGICAL :: snowonly
   END TYPE tpollut
   TYPE tbuildup
      INTEGER(KIND=INT16) :: normalizer
      INTEGER(KIND=INT16) :: functype
      REAL(KIND=REAL64), DIMENSION(3) :: coeff
      REAL(KIND=REAL64) :: maxdays
   END TYPE tbuildup
   TYPE twashoff
      INTEGER(KIND=INT16) :: functype
      REAL(KIND=REAL64) :: coeff
      REAL(KIND=REAL64) :: expon
      REAL(KIND=REAL64) :: sweepeffic
      REAL(KIND=REAL64) :: bmpeffic
   END TYPE twashoff
   TYPE tlanduse
      CHARACTER(LEN=20) :: id
      REAL(KIND=REAL64) :: sweepinterval
      REAL(KIND=REAL64) :: sweepremoval
      REAL(KIND=REAL64) :: sweepdays0
      TYPE(tbuildup), DIMENSION(12) :: buildupfunc
      TYPE(twashoff), DIMENSION(12) :: washofffunc
   END TYPE tlanduse
   TYPE trptflags
      LOGICAL(KIND=INT8) :: report
      LOGICAL(KIND=INT8) :: input
      INTEGER(KIND=INT8) :: subcatchments
      INTEGER(KIND=INT8) :: nodes
      INTEGER(KIND=INT8) :: links
      LOGICAL(KIND=INT8) :: continuity
      LOGICAL(KIND=INT8) :: flowstats
      LOGICAL(KIND=INT8) :: nodestats
      LOGICAL(KIND=INT8) :: controls
      INTEGER(KIND=INT16) :: linesperpage
   END TYPE trptflags
   TYPE trunofftotals
      REAL(KIND=REAL64) :: RAINFALL
      REAL(KIND=REAL64) :: evap
      REAL(KIND=REAL64) :: infil
      REAL(KIND=REAL64) :: runoff
      REAL(KIND=REAL64) :: initstorage
      REAL(KIND=REAL64) :: finalstorage
      REAL(KIND=REAL64) :: initsnowcover
      REAL(KIND=REAL64) :: finalsnowcover
      REAL(KIND=REAL64) :: snowremoved
      REAL(KIND=REAL64) :: pcterror
   END TYPE trunofftotals
   TYPE tloadingtotals
      REAL(KIND=REAL64) :: initload
      REAL(KIND=REAL64) :: buildup
      REAL(KIND=REAL64) :: deposition
      REAL(KIND=REAL64) :: sweeping
      REAL(KIND=REAL64) :: bmpremoval
      REAL(KIND=REAL64) :: infil
      REAL(KIND=REAL64) :: runoff
      REAL(KIND=REAL64) :: finalload
      REAL(KIND=REAL64) :: pcterror
   END TYPE tloadingtotals
   TYPE tgwatertotals
      REAL(KIND=REAL64) :: infil
      REAL(KIND=REAL64) :: upperevap
      REAL(KIND=REAL64) :: lowerevap
      REAL(KIND=REAL64) :: lowerperc
      REAL(KIND=REAL64) :: gwater
      REAL(KIND=REAL64) :: initstorage
      REAL(KIND=REAL64) :: finalstorage
      REAL(KIND=REAL64) :: pcterror
   END TYPE tgwatertotals
   TYPE troutingtotals
      REAL(KIND=REAL64) :: dwinflow
      REAL(KIND=REAL64) :: wwinflow
      REAL(KIND=REAL64) :: gwinflow
      REAL(KIND=REAL64) :: iiinflow
      REAL(KIND=REAL64) :: exinflow
      REAL(KIND=REAL64) :: flooding
      REAL(KIND=REAL64) :: outflow
      REAL(KIND=REAL64) :: reacted
      REAL(KIND=REAL64) :: initstorage
      REAL(KIND=REAL64) :: finalstorage
      REAL(KIND=REAL64) :: pcterror
   END TYPE troutingtotals
   TYPE tsysstats
      REAL(KIND=REAL64) :: mintimestep
      REAL(KIND=REAL64) :: maxtimestep
      REAL(KIND=REAL64) :: avgtimestep
      REAL(KIND=REAL64) :: avgstepcount
      REAL(KIND=REAL64) :: steadystatecount
   END TYPE tsysstats
   TYPE trainstats
      REAL(KIND=REAL64) :: startdate
      REAL(KIND=REAL64) :: enddate
      INTEGER(KIND=INT32) :: periodsrain
      INTEGER(KIND=INT32) :: periodsmissing
      INTEGER(KIND=INT32) :: periodsmalfunc
   END TYPE trainstats
   TYPE tsubcatchstats
      REAL(KIND=REAL64) :: precip
      REAL(KIND=REAL64) :: runon
      REAL(KIND=REAL64) :: evap
      REAL(KIND=REAL64) :: infil
      REAL(KIND=REAL64) :: runoff
      REAL(KIND=REAL64) :: maxflow
   END TYPE tsubcatchstats
   TYPE tnodestats
      REAL(KIND=REAL64) :: avgdepth
      REAL(KIND=REAL64) :: maxdepth
      REAL(KIND=REAL64) :: maxdepthdate
      REAL(KIND=REAL64) :: maxdepthchange
      REAL(KIND=REAL64) :: volflooded
      REAL(KIND=REAL64) :: timeflooded
      REAL(KIND=REAL64) :: timesurcharged
      REAL(KIND=REAL64) :: timecourantcritical
      REAL(KIND=REAL64) :: totlatflow
      REAL(KIND=REAL64) :: maxlatflow
      REAL(KIND=REAL64) :: maxinflow
      REAL(KIND=REAL64) :: maxoverflow
      REAL(KIND=REAL64) :: maxpondedvol
      REAL(KIND=REAL64) :: maxinflowdate
      REAL(KIND=REAL64) :: maxoverflowdate
   END TYPE tnodestats
   TYPE tstoragestats
      REAL(KIND=REAL64) :: avgvol
      REAL(KIND=REAL64) :: maxvol
      REAL(KIND=REAL64) :: maxflow
      REAL(KIND=REAL64) :: losses
      REAL(KIND=REAL64) :: maxvoldate
   END TYPE tstoragestats
   TYPE toutfallstats
      REAL(KIND=REAL64) :: avgflow
      REAL(KIND=REAL64) :: maxflow
      REAL(KIND=REAL64), DIMENSION(MAX_NUM_POLLUTANTS) :: totalload
      INTEGER(KIND=INT16) :: totalperiods
   END TYPE toutfallstats
   TYPE tpumpstats
      REAL(KIND=REAL64) :: utilized
      REAL(KIND=REAL64) :: minflow
      REAL(KIND=REAL64) :: avgflow
      REAL(KIND=REAL64) :: maxflow
      REAL(KIND=REAL64) :: VOLUME
      REAL(KIND=REAL64) :: energy
      REAL(KIND=REAL64) :: offcurvelow
      REAL(KIND=REAL64) :: offcurvehigh
      INTEGER(KIND=INT16) :: startups
      INTEGER(KIND=INT16) :: totalperiods
   END TYPE tpumpstats
   TYPE tlinkstats
      REAL(KIND=REAL64) :: maxflow
      REAL(KIND=REAL64) :: maxflowdate
      REAL(KIND=REAL64) :: maxveloc
      REAL(KIND=REAL64) :: maxvelocdate
      REAL(KIND=REAL64) :: maxdepth
      REAL(KIND=REAL64) :: avgflowchange
      REAL(KIND=REAL64) :: avgfroude
      REAL(KIND=REAL64) :: timesurcharged
      REAL(KIND=REAL64) :: timefullupstream
      REAL(KIND=REAL64) :: timefulldnstream
      REAL(KIND=REAL64) :: timefullflow
      REAL(KIND=REAL64) :: timecapacitylimited
      REAL(KIND=REAL64), DIMENSION(MAX_FLOW_CLASSES) :: timeinflowclass
      REAL(KIND=REAL64) :: timecourantcritical
      INTEGER(KIND=INT32) :: flowturns
      INTEGER(KIND=INT16) :: flowturnsign
   END TYPE tlinkstats
   TYPE tmaxstats
      INTEGER(KIND=INT16) :: objtype
      INTEGER(KIND=INT16) :: index
      REAL(KIND=REAL64) :: value
   END TYPE tmaxstats
   TYPE trptfield
      CHARACTER(LEN=80) :: fieldname
      CHARACTER(LEN=80) :: units
      LOGICAL :: enabled
      INTEGER(KIND=INT16) :: fieldprecision
   END TYPE trptfield
   PUBLIC :: AFDPERCFS, ALLOW_PONDING, BASKETHANDLE, BIG, BMP_REMOVAL_LOAD, BOTH, BOTTOM_ORIFICE, &
         & BUILDUP_LOAD, CATENARY, CFS, CIRCULAR, CMDPERCFS, CMHPERCFS, CMS, CNinfil, CONCEN, &
         & CONCEN_INFLOW, CONSTANT_EVAP, CONTROL, CONTROL_CURVE, CSTR, CUMULATIVE_RAINFALL, &
         & CURVE_NUMBER, CUSTOM, CUTOFF_DIVIDER, DAILY_PATTERN, DEPOSITION_LOAD, DEPTH_OFFSET, &
         & DEPTH_TOL, DIVERSION_CURVE, DN_CRITICAL, DN_DRY, DRY, DRYONLY, &
         & DRY_STEP, DRY_WEATHER_INFLOW, DUMMY, DW, D_W, EGGSHAPED, EKW, ELEV_OFFSET, &
         & EMC_WASHOFF, END_DATE, END_TIME, EVAPRATE, EXPON_BUILDUP, EXPON_WASHOFF, &
         & EXTERNAL_BUILDUP, EXTERNAL_INFLOW, E_ALL, E_AQUIFER, E_COMPATIBILITY, E_CONDUIT, &
         & E_COUNT, E_CURVE, E_DIVIDER, E_GAGE, E_LANDUSE, E_NODE, E_NONE, E_ORIFICE, E_OUTFALL, &
         & E_OUTLET, E_POLLUT, E_PUMP, E_SHAPE, E_SNOWMELT, E_SUBCATCH, E_TRANSECT, E_TSERIES, &
         & E_UNITHYD, E_WEIR, FILE_EVAP, FILE_TEMP, FILE_WIND, FILLED_CIRCULAR
   PUBLIC :: FIXED_OUTFALL, FLOW, FLOW_TOL, FLOW_UNITS, FORCE_MAIN, FORCE_MAIN_EQN, FREE_OUTFALL, &
         & FROUDE, FUDGE, FULL_DAMPING, FUNCTIONAL, GAinfil, GOTHIC, GPM, GPMPERCFS, GRAVITY, &
         & GREEN_AMPT, GROUNDWATER_INFLOW, GWFLOW, HORIZ_ELLIPSE, HORSESHOE, HOrtinfil, HORTON, &
         & HOTSTART_FILE, HOURLY_PATTERN, H_W, IDEAL_PUMP, IGNORE_GWATER, IGNORE_RAINFALL, &
         & IGNORE_ROUTING, IGNORE_SNOWMELT, IMPERV0, IMPERV1, INERT_DAMPING, INFIL_LOAD, &
         & INFIL_MODEL, INFLOWS_FILE, IRREGULAR, JUNCTION, KPAPERPSI, KW, KWPERHP, LANDAREA, &
         & LENGTH, LENGTHENING_STEP, LID, LINK, LINK_CAPACITY, LINK_DEPTH, LINK_FLOW, &
         & LINK_FROUDE, LINK_OFFSETS, LINK_QUAL, LINK_VELOCITY, LPERFT3, LPMPERCFS, LPSPERCFS, &
         & M3PERFT3, MAGICNUMBER, MASS, MASS_INFLOW, MAXFILESIZE, MAXFNAME, MAXLINE, MAXMSG, &
         & MAXSTATES, MAXTOKS, MAX_FLOW_CLASSES, MAX_LINK_RESULTS, MAX_LINK_TYPES, &
         & MAX_NODE_RESULTS, MAX_NUM_POLLUTANTS, MAX_OBJ_TYPES, MAX_SUBCATCH_RESULTS, &
         & MAX_SYS_RESULTS, MG, MGD, MGDPERCFS, MIN_EXCESS_DEPTH, MIN_RUNOFF
   PUBLIC :: MIN_RUNOFF_FLOW, MIN_SLOPE, MIN_SURFAREA, MIN_TOTAL_DEPTH, MIN_WQ_DEPTH, MIN_WQ_FLOW, &
         & MISSING, MLD, MLDPERCFS, MMPERINCH, MODIFIED, MOD_BASKET, MONTHLY_EVAP, &
         & MONTHLY_PATTERN, MONTHLY_WIND, MPERFT, MSECPERDAY, NA, NO, NODE_DEPTH, NODE_HEAD, &
         & NODE_INFLOW, NODE_LATFLOW, NODE_OVERFLOW, NODE_QUAL, NODE_VOLUME, NORMAL, &
         & NORMAL_OUTFALL, NO_BUILDUP, NO_DAMPING, NO_FILE, NO_ROUTING, NO_TEMP, NO_WASHOFF, &
         & N_SHAPE_TBL, N_TRANSECT_TBL, OUTFLOWS_FILE, OVERFLOW_DIVIDER, PARABOLIC, &
         & PARTIAL_DAMPING, PERV, PER_AREA, PER_CURB, PHI, PI, PLUG, POWERFUNC, POWER_BUILDUP, &
         & PSIPERFT, PUMP1_CURVE, PUMP2_CURVE, PUMP3_CURVE, PUMP4_CURVE, P_TINY, RAINDEPTH, &
         & RAINFALL, RAINFALL_FILE, RAINFALL_INTENSITY, RAINFALL_VOLUME, RAIN_FILE, &
         & RAIN_TSERIES, RATING_CURVE, RATING_WASHOFF, RDII_FILE, RDII_INFLOW, RECOVERY, &
         & RECT_CLOSED, RECT_OPEN, RECT_ROUND, RECT_TRIANG, REMOVAL, REPORT_START_DATE, &
         & REPORT_START_TIME, REPORT_STEP, ROUTE_MODEL, ROUTE_STEP, RUNOFF_FILE, RUNOFF_LOAD, &
         & SATUR_BUILDUP, SAVE_FILE
   PUBLIC :: SCRATCH_FILE, SECPERDAY, SEMICIRCULAR, SEMIELLIPTICAL, SF, SI, SIDEFLOW_WEIR, &
         & SIDE_ORIFICE, SI_GRAVITY, SKIP_STEADY_STATE, SLOPE, SLOPE_WEIGHTING, SOME, &
         & START_DATE, START_TIME, STORAGE_CURVE, SUBCATCH_GW_FLOW, SUBCATCH_LOSSES, &
         & SUBCATCH_RAINFALL, SUBCATCH_RUNOFF, SUBCATCH_SNOWDEPTH, SUBCATCH_WASHOFF, &
         & SUBCRITICAL, SUPCRITICAL, SWEEPING_LOAD, SWEEP_END, SWEEP_START, SWMM3, SWMM4, SWMM5, &
         & SYS_DWFLOW, SYS_EVAPORATION, SYS_EXFLOW, SYS_FLOODING, SYS_GWFLOW, SYS_IIFLOW, &
         & SYS_INFLOW, SYS_LOSSES, SYS_OUTFLOW, SYS_RAINFALL, SYS_RUNOFF, SYS_SNOWDEPTH, &
         & SYS_STORAGE, SYS_TEMPERATURE, S_AQUIFER, S_BACKDROP, S_BUILDUP, S_CONDUIT, S_CONTROL, &
         & S_COORDINATE, S_COVERAGE, S_CURVE, S_DIVIDER, S_DWF, S_EVAP, S_FILE, S_GROUNDWATER, &
         & S_INFIL, S_INFLOW, S_JUNCTION, S_LABEL, S_LANDUSE, S_LID_CONTROL, S_LID_USAGE, &
         & S_LOADING, S_LOSSES, S_MAP, S_OPTION, S_ORIFICE, S_OUTFALL, S_OUTLET, S_PATTERN, &
         & S_POLLUTANT, S_POLYGON, S_PROFILE, S_PUMP, S_RAINGAGE, S_RDII, S_REPORT, S_SNOWMELT
   PUBLIC :: S_STORAGE, S_SUBAREA, S_SUBCATCH, S_SYMBOL, S_TAG, S_TEMP, S_TIMESERIES, S_TITLE, &
         & S_TRANSECT, S_TREATMENT, S_UNITHYD, S_VERTICES, S_WASHOFF, S_WEIR, S_XSECTION, &
         & TABULAR, TABULAR_DIVIDER, taquifer, tbuildup, tconduit, tcurvenum, tdivider, &
         & tdwfinflow, TEMPDIR, TEMPERATURE, TEMPERATURE_EVAP, tevap, textinflow, tfile, tgage, &
         & tgrnampt, tgroundwater, tgwatertotals, thorton, TIDAL_CURVE, TIDAL_OUTFALL, &
         & TIMEPATTERN, TIMESERIES_EVAP, TIMESERIES_OUTFALL, tlandfactor, tlanduse, tlink, &
         & tlinkstats, tloadingtotals, tmaxstats, tnode, tnodestats, torifice, toutfall, &
         & toutfallstats, toutlet, TO_IMPERV, TO_OUTLET, TO_PERV, tpattern, tpollut, tpump, &
         & tpumpstats, trainstats, TRANSVERSE_WEIR, TRAPEZOIDAL, TRAPEZOIDAL_WEIR, trdiiinflow, &
         & TRIANGULAR, troutingtotals, trptfield, trptflags, trunofftotals, TSERIES_TEMP, &
         & tshape, tsnow, tsnowmelt, tsnowpack, tstorage, tstoragestats, tsubarea, tsubcatch, &
         & tsubcatchstats, tsysstats, ttable
   PUBLIC :: ttableentry, ttemp, ttransect, ttreatment, tunithyd, twashoff, tweir, twind, txsect, &
         & TYPE1_PUMP, TYPE2_PUMP, TYPE3_PUMP, TYPE4_PUMP, UG, UP_CRITICAL, UP_DRY, US, &
         & USE_FILE, VARIABLE_STEP, VERSION, VERT_ELLIPSE, VNOTCH_WEIR, VOLUME, VOLUME_TOL, &
         & WEEKEND_PATTERN, WEIR_DIVIDER, WET_STEP, WINDSPEED, YES, ZERO
   !
   ! End of declarations
   !

   !, MAXFNAME,MAXMSG, MAX_FLOW_CLASSES
   !kind= 1
   !kind= 2
   !integer, parameter :: MAXFNAME = 259            ! Max. # characters in file name
   !integer, parameter :: MAXMSG = 1024           ! Max. # characters in message text
   !integer(kind=K2), parameter :: MAX_FLOW_CLASSES = 7
   !

   !-----------------
   ! FILE INFORMATION
   !-----------------
   !kind =4
   ! file name
   ! NO_FILE, SCRATCH, USE, or SAVE
   !FILE*         file                 ! FILE structure pointer
   ! current state (OPENED, CLOSED)

   !-----------------------------------------
   ! LINKED LIST ENTRY FOR TABLES/TIME SERIES
   !-----------------------------------------
   !typedef struct TableEntry TTableEntry
   !type(TableEntry) :: TTableEntry

   !-------------------------
   ! CURVE/TIME SERIES OBJECT
   !-------------------------
   !char*         ID              ! Table/time series ID
   ! FILE structure pointer
   ! Table/time series ID
   ! type of curve tabulated
   ! reference to some other object            !(5.0.010 - LR)
   ! smallest x-value interval                 !(5.0.014 - LR)
   ! last input date for time series
   ! current bracket on x-values
   ! current bracket on y-values
   ! first data point
   ! last data point
   ! current data point

   !-----------------
   ! RAIN GAGE OBJECT
   !-----------------
   ! external data file                        !(5.0.014 - LR)
   ! raingage name
   ! data from time series or file
   ! rainfall data time series index
   ! name of rainfall data file
   ! station number
   ! starting date of data read from file
   ! ending date of data read from file
   ! intensity, volume, cumulative
   ! recording time interval (seconds)
   ! rain depth units (US or SI)

   ! snow catch deficiency correction
   ! starting byte position in Rain file
   ! ending byte position in Rain file
   ! current byte position in Rain file
   ! cumulative rainfall
   ! units conversion factor (to inches or mm)
   ! start date of current rainfall
   ! end date of current rainfall
   ! next date with recorded rainfall
   ! current rainfall (in/hr or mm/hr)
   ! next rainfall (in/hr or mm/hr)
   ! rainfall value used for reported results
   !integer :: isUsed          ! TRUE if gage used by any subcatchment
   !integer :: isCurrent       ! TRUE if gage's rainfall is current        !(5.0.012 - RD)
   ! index of gage with same rain timeseries
   ! TRUE if gage used by any subcatchment

   !-------------------
   ! TEMPERATURE OBJECT
   !-------------------
   ! TRUE if gage's rainfall is current        !(5.0.012 - RD)
   ! data from time series or file
   ! temperature data time series index
   ! starting date of data read from file
   ! elev. of study area (ft)
   ! latitude (degrees)

   ! longitude correction (hours)
   ! air temperature (deg F)
   ! previous day's max. temp. (deg F)
   ! saturation vapor pressure (in Hg)
   ! psychrometric constant

   !-----------------
   ! WINDSPEED OBJECT
   !-----------------
   ! tangent of latitude angle
   ! monthly or file data
   ! monthly avg. wind speed (mph)

   !------------
   ! SNOW OBJECT
   !------------
   ! wind speed (mph)
   ! temp. dividing rain from snow (deg F)
   ! antecedent temp. index parameter
   ! ratio of neg. melt to melt coeff.
   ! imperv. area curves w/ 10 pts.each)
   ! areal depletion curves (pervious &
   ! snowmelt season

   !-------------------
   ! EVAPORATION OBJECT
   !-------------------
   ! total snow plowed out of system (ft3)
   ! type of evaporation data
   ! time series index
   ! monthly evaporation values
   ! monthly pan coeff. values
   !integer :: dryOnly         ! true if evaporation only in dry periods   !(5.0.019 - LR)
   ! soil recovery factor pattern              !(5.0.014 - LR)
   ! true if evaporation only in dry periods   !(5.0.019 - LR)
   ! current evaporation rate (ft/sec)

   !--------------------------------------------------------
   !  Infiltration objects are now declared in infil.h                           !(5.0.019 - LR)
   !--------------------------------------------------------

   !-------------------
   ! AQUIFER OBJECT
   !-------------------
   ! current soil recovery factor              !(5.0.014 - LR)
   ! aquifer name
   ! soil porosity
   ! soil wilting point
   ! soil field capacity
   ! soil hyd. conductivity (ft/sec)
   ! slope of conductivity v. moisture curve
   ! slope of tension v. moisture curve
   ! evaporation available in upper zone
   ! evap depth existing in lower zone (ft)
   ! coeff. for losses to deep GW (ft/sec)
   ! elevation of bottom of aquifer (ft)
   ! initial water table elevation (ft)

   !------------------------
   ! GROUNDWATER OBJECT
   !------------------------
   ! initial moisture content of unsat. zone
   ! index of associated gw aquifer
   ! index of node receiving gw flow
   ! elevation of ground surface (ft)
   ! ground water outflow coeff. & exponent
   ! surface water outflow coeff. & exponent
   ! surf./ground water interaction coeff.
   ! fixed surface water water depth (ft)
   ! elevation of receiving node invert (ft)
   ! upper zone moisture content
   ! depth of saturated zone (ft)
   ! gw outflow from previous time period (cfs)
   ! gw outflow from current time period (cfs)

   !----------------
   ! SNOWMELT OBJECT
   !----------------
   ! Snowmelt objects contain parameters that describe the melting
   ! process of snow packs on 3 different types of surfaces:
   !   1 - plowable impervious area
   !   2 - non-plowable impervious area
   !   3 - pervious area
   ! max. infil. upper zone can accept (ft)    !(5.0.019 - LR)
   ! snowmelt parameter set name
   ! fraction of impervious area plowable
   ! snow depth for 100% cover
   ! min. melt coeff. for each surface (ft/sec-F)
   ! max. melt coeff. for each surface (ft/sec-F)
   ! base temp. for melting (F)
   ! free water capacity / snow depth
   ! initial snow depth on each surface (ft)
   ! initial free water in snow pack (ft)
   ! depth at which plowing begins (ft)
   ! fractions moved to other areas by plowing
   ! index of subcatch receiving plowed snow

   !----------------
   ! SNOWPACK OBJECT
   !----------------
   ! Snowpack objects describe the state of the snow melt process on each
   ! of 3 types of snow surfaces.
   ! melt coeff. for each surface (ft/sec-F)
   ! index of snow melt parameter set
   ! fraction of total area of each surface
   ! depth of snow pack (ft)
   ! depth of free water in snow pack (ft)
   ! cold content of snow pack
   ! antecedent temperature index (deg F)
   ! initial ASC of linear ADC
   ! initial AWESI of linear ADC
   ! final AWESI of linear ADC

   !---------------
   ! SUBAREA OBJECT
   !---------------
   ! An array of 3 subarea objects is associated with each subcatchment object.
   ! They describe the runoff process on 3 types of surfaces:
   !   1 - impervious with no depression storage
   !   2 - impervious with depression storage
   !   3 - pervious
   ! immediate melt (ft)
   ! code indicating where outflow is sent
   ! fraction of outflow to outlet
   ! Manning's n
   ! fraction of total area
   ! depression storage (ft)
   ! overland flow factor
   ! inflow rate (ft/sec)
   ! runoff rate (ft/sec)

   !-------------------------
   ! LAND AREA LANDUSE FACTOR
   !-------------------------
   ! depth of surface runoff (ft)
   !double*       buildup         ! array of buildups for each pollutant
   !real(kind=dpo), dimension(:) :: buildup         ! array of buildups for each pollutant
   ! fraction of land area with land use
   ! array of buildups for each pollutant, TODO:dim fixed

   !--------------------
   ! SUBCATCHMENT OBJECT
   !--------------------
   ! date/time of last street sweeping
   ! subcatchment name
   ! reporting flag
   ! raingage index
   ! outlet node index
   ! outlet subcatchment index
   ! infiltration object index
   ! sub-area data
   ! overland flow width (ft)
   ! area (ft2)
   ! fraction impervious
   ! slope (ft/ft)
   !double*       initBuildup     ! initial pollutant buildup (mass/ft2)
   ! total curb length (ft)

   !TLandFactor*  landFactor      ! array of land use factors
   !TGroundwater* groundwater     ! associated groundwater data
   !TSnowpack*    snowpack        ! associated snow pack data
   ! initial pollutant buildup (mass/ft2)
   ! array of land use factors !TODO:dim fixed
   ! associated groundwater data !TODO:dim fixed

   ! associated snow pack data !TODO:dim fixed
   ! area devoted to LIDs (ft2)                !(5.0.019 - LR)
   ! current rainfall (ft/sec)
   ! current infil + evap losses (ft/sec)
   ! runon from other subcatchments (cfs)
   ! previous runoff (cfs)
   ! current runoff (cfs)
   ! previous snow depth (ft)

   !double*  oldQual         ! previous runoff quality (mass/L)
   !double*  newQual         ! current runoff quality (mass/L)
   !double*  pondedQual      ! ponded surface water quality (mass/ft3)
   !double*  totalLoad       ! total washoff load (lbs or kg)
   ! current snow depth (ft)
   ! previous runoff quality (mass/L)
   ! current runoff quality (mass/L)
   ! ponded surface water quality (mass/ft3)

   !-----------------------
   ! TIME PATTERN DATA
   !-----------------------
   ! total washoff load (lbs or kg)
   ! time pattern name
   ! time pattern type code
   ! number of factors

   !------------------------------
   ! DIRECT EXTERNAL INFLOW OBJECT
   !------------------------------
   ! time pattern factors
   ! pollutant index (flow = -1)
   ! CONCEN or MASS
   ! index of inflow time series
   ! baseline time pattern                      !(5.0.014 - LR)
   ! units conversion factor for mass inflow
   ! constant baseline value
   !struct ExtInflow* next       ! pointer to next inflow data object
   ! time series scaling factor

   !-------------------------------
   ! DRY WEATHER FLOW INFLOW OBJECT
   !-------------------------------
   ! pointer to next inflow data object
   ! pollutant index (flow = -1)
   ! average value (cfs or concen.)
   !struct DwfInflow* next        ! pointer to next inflow data object
   ! monthly, daily, hourly, weekend time patterns
   !typedef struct DwfInflow TDwfInflow

   !-------------------
   ! RDII INFLOW OBJECT
   !-------------------
   ! pointer to next inflow data object
   ! index of unit hydrograph

   !-----------------------------
   ! UNIT HYDROGRAPH GROUP OBJECT
   !-----------------------------
   ! area of sewershed (ft2)
   ! name of the unit hydrograph object
   ! index of rain gage
   ! max. initial abstraction (IA) (in or mm)  !(5.0.015 - LR)
   ! IA recovery rate (in/day or mm/day)       !(5.0.015 - LR)
   ! starting IA (in or mm)                    !(5.0.015 - LR)
   ! fraction of rainfall becoming I&I
   ! time base of each UH in each month (sec)

   !-----------------
   ! TREATMENT OBJECT
   !-----------------
   ! time to peak of each UH in each month (sec)
   !MathExpr*    equation        ! treatment eqn. as tokenized math terms    !(5.0.010 - LR)
   !type(MathExpr) :: equation        ! treatment eqn. as tokenized math terms    !(5.0.010 - LR)
   !!TODO: add this later

   !------------
   ! NODE OBJECT
   !------------
   ! treatment equation type: REMOVAL/CONCEN
   ! node ID
   ! node type code
   ! index of node's sub-category
   ! reporting flag
   ! invert elevation (ft)
   ! initial storage level (ft)
   ! initial qual concentration
   ! dist. from invert to surface (ft)
   ! added depth under surcharge (ft)

   !TExtInflow*   extInflow       ! pointer to external inflow data
   !TDwfInflow*   dwfInflow       ! pointer to dry weather flow inflow data
   !TRdiiInflow*  rdiiInflow      ! pointer to RDII inflow data
   !TTreatment*   treatment       ! array of treatment data
   ! area filled by ponded water (ft2)
   ! pointer to external inflow data
   ! pointer to dry weather flow inflow data
   ! pointer to RDII inflow data

   ! array of treatment data
   !character*1 ::          updated         ! true if state has been updated
   ! number of outflow links
   ! true if state has been updated
   ! top of highest connecting conduit (ft)
   ! total inflow (cfs)
   ! total outflow (cfs)
   ! previous volume (ft3)
   ! current volume (ft3)
   ! max. storage available (ft3)
   ! overflow rate (cfs)
   ! previous water depth (ft)
   ! current water depth (ft)
   ! previous lateral inflow (cfs)

   !double*       oldQual         ! previous quality state
   !double*       newQual         ! current quality state
   ! current lateral inflow (cfs)
   ! previous quality state

   !double*       wStored  originally commented out    !(5.0.018 - LR)

   ! current quality state
   ! previous flow inflow

   !---------------
   ! OUTFALL OBJECT
   !---------------
   ! previous net inflow
   ! outfall type code
   ! true if contains flap gate
   ! fixed outfall stage (ft)
   ! index of tidal stage curve

   !--------------------
   ! STORAGE UNIT OBJECT
   !--------------------
   ! index of outfall stage time series
   ! fraction of evaporation realized
   ! surface area at zero height (ft2)
   ! coeff. of area v. height curve
   ! exponent of area v. height curve
   !TGrnAmpt*   infil             ! ptr. to infiltration object               !(5.0.015 - LR)
   ! index of tabulated area v. height curve
   ! ptr. to infiltration object               !(5.0.015 - LR) !TODO: add this later
   ! hydraulic residence time (sec)
   ! evaporation loss (ft3)                    !(5.0.019 - LR)

   !--------------------
   ! FLOW DIVIDER OBJECT
   !--------------------
   ! evap + infil losses (ft3)                 !(5.0.018 - LR)
   ! index of link with diverted flow
   ! divider type code
   ! minimum inflow for diversion (cfs)
   ! flow when weir is full (cfs)
   ! height of weir (ft)
   ! weir discharge coeff.

   !-----------------------------
   ! CROSS SECTION DATA STRUCTURE
   !-----------------------------
   ! index of inflow v. diverted flow curve
   ! type code of cross section shape
   ! type of culvert (if any)                  !(5.0.014 - LR)
   ! index of transect/shape (if applicable)   !(5.0.010 - LR)
   ! depth when full (ft)
   ! width at widest point (ft)
   ! area when full (ft2)
   ! hyd. radius when full (ft)
   ! section factor when full (ft^4/3)

   ! These variables have different meanings depending on section shape
   ! section factor at max. flow (ft^4/3)
   ! depth of bottom section
   ! area of bottom section
   ! slope of bottom section

   !--------------------------------------
   ! CROSS SECTION TRANSECT DATA STRUCTURE
   !--------------------------------------
   ! radius of bottom section
   ! size of transect geometry tables          !(5.0.010 - LR)
   ! section ID
   ! depth when full (ft)
   ! area when full (ft2)
   ! hyd. radius when full (ft)
   ! width at widest point (ft)
   ! section factor at max. flow (ft^4/3)
   ! area at max. flow (ft2)

   ! floodplain / channel length     !(5.0.015 - LR)
   ! Manning's n
   ! table of area v. depth
   ! table of hyd. radius v. depth
   ! table of top width v. depth

   !-------------------------------------                                        !(5.0.010 - LR)
   ! CUSTOM CROSS SECTION SHAPE STRUCTURE                                        !(5.0.010 - LR)
   !-------------------------------------                                        !(5.0.010 - LR)
   ! size of geometry tables
   ! size of shape geometry tables             !(5.0.010 - LR)
   ! index of shape curve            !(5.0.010 - LR)
   ! size of geometry tables         !(5.0.010 - LR)
   ! area when full                  !(5.0.010 - LR)
   ! hyd. radius when full           !(5.0.010 - LR)
   ! max. width                      !(5.0.010 - LR)
   ! max. section factor             !(5.0.010 - LR)
   ! area at max. section factor     !(5.0.010 - LR)
   ! table of area v. depth          !(5.0.010 - LR)
   ! table of hyd. radius v. depth   !(5.0.010 - LR)

   !------------
   ! LINK OBJECT
   !------------
   ! table of top width v. depth     !(5.0.010 - LR)
   ! link ID
   ! link type code
   ! index of link's sub-category
   ! reporting flag
   ! start node index
   ! end node index
   ! ht. above start node invert (ft)          !(5.0.012 - LR)
   ! ht. above end node invert (ft)            !(5.0.012 - LR)
   ! cross section data
   ! initial flow (cfs)
   ! initial qual concentration
   ! constraint on max. flow (cfs)
   ! inlet loss coeff.
   ! outlet loss coeff.
   !integer ::           hasFlapGate     ! true if flap gate present
   ! avg. loss coeff.

   ! true if flap gate present
   ! previous flow rate (cfs)
   ! current flow rate (cfs)
   ! previous flow depth (ft)
   ! current flow depth (ft)
   ! previous flow volume (ft3)
   ! current flow volume (ft3)
   ! flow when full (cfs)
   ! current control setting                   !(5.0.010 - LR)
   ! target control setting                    !(5.0.010 - LR)
   !double*       oldQual         ! previous quality state
   !double*       newQual         ! current quality state
   ! Froude number
   ! previous quality state
   ! current quality state
   ! flow classification
   !signed char   direction       ! flow direction flag
   ! change in flow w.r.t. head (ft2/sec)
   ! flow direction flag

   !---------------
   ! CONDUIT OBJECT
   !---------------
   ! flap gate closed flag
   ! conduit length (ft)
   !char          barrels         ! number of barrels
   ! Manning's n

   ! number of barrels !kind = 1
   ! modified conduit length (ft)
   ! roughness factor for DW routing
   ! slope
   ! discharge factor
   ! max. flow (cfs)
   ! upstream & downstream areas (ft2)
   ! upstream & downstream flows per barrel (cfs)
   ! double        aMid            ! average flow area (ft2)                   !(5.0.013 - LR)
   ! previous values of q1 & q2 (cfs)
   ! capacity limited flag                     !(5.0.012 - LR)
   ! super-critical flow flag

   !------------
   ! PUMP OBJECT
   !------------
   ! local losses flag
   ! pump type
   ! pump curve table index
   ! initial speed setting                     !(5.0.010 - LR)
   ! startup depth (ft)                        !(5.0.010 - LR)
   ! shutoff depth (ft)                        !(5.0.010 - LR)
   ! minimum pt. on pump curve                 !(5.0.012 - LR)

   !---------------
   ! ORIFICE OBJECT
   !---------------
   ! maximum pt. on pump curve                 !(5.0.012 - LR)
   ! orifice type code
   ! orifice shape code
   ! discharge coeff.

   ! time to open/close (sec)
   ! coeff. for orifice flow (ft^2.5/sec)      !(5.0.012 - LR)
   ! inlet depth where weir flow begins (ft)   !(5.0.012 - LR)
   ! coeff. for weir flow (cfs)                !(5.0.012 - LR)
   ! equivalent length (ft)

   !------------
   ! WEIR OBJECT
   !------------
   ! equivalent surface area (ft2)
   ! weir type code
   !double        crestHt         ! crest height above node invert (ft)     !(5.0.012 - LR)
   ! weir shape code
   ! discharge coeff.
   ! discharge coeff. for ends

   ! end contractions
   ! cDisch for equiv. orifice under surcharge
   ! equivalent length (ft)
   ! slope for Vnotch & Trapezoidal weirs

   !---------------------
   ! OUTLET DEVICE OBJECT
   !---------------------
   !double       crestHt         ! crest ht. above node invert (ft)        !(5.0.012 - LR)
   ! equivalent surface area (ft2)
   ! discharge coeff.
   ! discharge exponent
   ! index of discharge rating curve

   !-----------------
   ! POLLUTANT OBJECT
   !-----------------
   ! rating curve type                         !(5.0.014 - LR)
   ! Pollutant ID
   ! units
   ! mass conversion factor
   ! dry weather sanitary flow concen.         !(5.0.017 - LR)
   ! precip. concen.
   ! groundwater concen.
   ! RDII concen.
   ! decay constant (1/sec)
   ! co-pollutant index
   !int           snowOnly        ! TRUE if buildup occurs only under snow
   ! co-pollutant fraction

   !------------------------
   ! BUILDUP FUNCTION OBJECT
   !------------------------
   ! TRUE if buildup occurs only under snow
   ! normalizer code (area or curb length)
   ! buildup function type code
   ! coeffs. of buildup function

   !------------------------
   ! WASHOFF FUNCTION OBJECT
   !------------------------
   ! time to reach max. buildup (days)
   ! washoff function type code
   ! function coeff.
   ! function exponent
   ! street sweeping fractional removal

   !---------------
   ! LANDUSE OBJECT
   !---------------
   ! best mgt. practice fractional removal
   ! landuse name
   ! street sweeping interval (days)
   ! fraction of buildup available for sweeping

   !  TODO: might need to use pointer to point to an literal array!!!
   !  TBuildup*     buildupFunc     ! array of buildup functions for pollutants
   !  TWashoff*     washoffFunc     ! array of washoff functions for pollutants
   ! days since last sweeping at start
   ! array of buildup functions for pollutants !TODO: dim fixed

   !--------------------------
   ! REPORTING FLAGS STRUCTURE
   !--------------------------
   !  char          report          ! TRUE if results report generated
   !  char          input           ! TRUE if input summary included
   !  char          subcatchments   ! TRUE if subcatchment results reported
   !  char          nodes           ! TRUE if node results reported
   !  char          links           ! TRUE if link results reported
   !  char          continuity      ! TRUE if continuity errors reported
   !  char          flowStats       ! TRUE if routing link flow stats. reported
   !  char          nodeStats       ! TRUE if routing node depth stats. reported
   !  char          controls        ! TRUE if control actions reported

   ! array of washoff functions for pollutants !TODO: dim fixed
   ! TRUE if results report generated
   ! TRUE if input summary included
   ! TRUE if subcatchment results reported
   ! TRUE if node results reported
   ! TRUE if link results reported
   ! TRUE if continuity errors reported
   ! TRUE if routing link flow stats. reported
   ! TRUE if routing node depth stats. reported
   ! TRUE if control actions reported

   !-------------------------------
   ! CUMULATIVE RUNOFF TOTALS
   !-------------------------------
   ! All volume totals are in ft.
   ! number of lines printed per page
   ! rainfall volume
   ! evaporation loss
   ! infiltration loss
   ! runoff volume
   ! inital surface storage
   ! final surface storage
   ! initial snow cover
   ! final snow cover
   ! snow removal

   !--------------------------
   ! CUMULATIVE LOADING TOTALS
   !--------------------------
   ! All loading totals are in lbs.
   ! continuity error (%)
   ! initial loading
   ! loading added from buildup
   ! loading added from wet deposition
   ! loading removed by street sweeping
   ! loading removed by BMPs
   ! loading removed by infiltration
   ! loading removed by runoff
   ! final loading

   !------------------------------
   ! CUMULATIVE GROUNDWATER TOTALS
   !------------------------------
   ! All GW flux totals are in feet.
   ! continuity error (%)
   ! surface infiltration
   ! upper zone evaporation loss
   ! lower zone evaporation loss
   ! percolation out of lower zone
   ! groundwater flow
   ! initial groundwater storage
   ! final groundwater storage

   !----------------------------
   ! CUMULATIVE ROUTING TOTALS
   !----------------------------
   ! All routing totals are in ft3.
   ! continuity error (%)
   ! dry weather inflow
   ! wet weather inflow
   ! groundwater inflow
   ! RDII inflow
   ! direct inflow
   ! internal flooding
   ! external outflow
   ! reaction losses
   ! initial storage volume
   ! final storage volume

   !-----------------------
   ! SYSTEM-WIDE STATISTICS
   !-----------------------

   !--------------------
   ! RAINFALL STATISTICS
   !--------------------

   !------------------------
   ! SUBCATCHMENT STATISTICS
   !------------------------

   !----------------
   ! NODE STATISTICS
   !----------------
   ! continuity error
   !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.012 - LR)

   !-------------------
   ! STORAGE STATISTICS
   !-------------------
   !(5.0.012 - LR)

   !-------------------
   ! OUTFALL STATISTICS
   !-------------------
   !(5.0.018 - LR)

   !----------------                                                             !(5.0.012 - LR)
   ! PUMP STATISTICS                                                             !(5.0.012 - LR)
   !----------------                                                             !(5.0.012 - LR)
   !allocatable
   !(5.0.012 - LR)
   !(5.0.022 - LR)
   !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.022 - LR)
   !(5.0.022 - LR)
   !(5.0.022 - LR)

   !----------------
   ! LINK STATISTICS
   !----------------
   !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.012 - LR)
   !(5.0.010 - LR)

   !-------------------------
   ! MAXIMUM VALUE STATISTICS
   !-------------------------
   !(5.0.010 - LR)
   ! either NODE or LINK
   ! node or link index

   !------------------
   ! REPORT FIELD INFO
   !------------------
   ! value of node or link statistic
   ! name of reported variable
   !char          Enabled         ! TRUE if appears in report table
   ! units of reported variable
   ! TRUE if appears in report table

END MODULE objects ! number of decimal places when reported
