MODULE consts
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: VERSION = 50021, MAGICNUMBER = 516114522, MAXTITLE = 3, MAXMSG = 1024, &
         & MAXLINE = 1024, MAXFNAME = 259, MAXTOKS = 40, MAXSTATES = 10, NA = -1
   REAL(KIND=REAL64), PARAMETER :: BIG = 1.0E10, P_TINY = 1.0E-6, ZERO = 1.0E-10, &
         & MISSING = -1.0E10, PI = 3.141592654, GRAVITY = 32.2, SI_GRAVITY = 9.81
   INTEGER, PARAMETER :: MAXFILESIZE = 2147483647
   REAL(KIND=REAL64), PARAMETER :: PHI = 1.486, MIN_RUNOFF_FLOW = 0.001, MIN_EXCESS_DEPTH = 0.0001,&
         & MIN_TOTAL_DEPTH = 0.004167, MIN_RUNOFF = 2.31481E-8, &
         & FLOW_TOL = 0.00001, DEPTH_TOL = 0.00001, VOLUME_TOL = 0.01, &
         & MIN_WQ_DEPTH = 0.01, MIN_WQ_FLOW = 0.001, FUDGE = 0.0001, &
         & GPMPERCFS = 448.831, AFDPERCFS = 1.9837, MGDPERCFS = 0.64632, &
         & IMGDPERCFS = 0.5382, LPSPERCFS = 28.317, LPMPERCFS = 1699.0, &
         & CMHPERCFS = 101.94, CMDPERCFS = 2446.6, MLDPERCFS = 2.4466, &
         & M3PERFT3 = 0.028317, LPERFT3 = 28.317, MPERFT = 0.3048, &
         & PSIPERFT = 0.4333, KPAPERPSI = 6.895, KWPERHP = 0.7457, &
         & SECPERDAY = 86400, MSECPERDAY = 8.64E7, MMPERINCH = 25.40
   CHARACTER(8), PARAMETER :: SEPSTR = " \t\n\r"
   INTEGER, PARAMETER :: MAX_NUM_POLLUTANTS = 6
   !  --------------------------------------------------
   !  Should be combined with enums.f95
   !  --------------------------------------------------

   !-----------------------------------------------------------------------------
   !   consts.h
   !
   !   Project: EPA SWMM5
   !   Version: 5.0
   !   Date:    6/19/07   (Build 5.0.010)
   !            1/21/09   (Build 5.0.014)
   !            11/18/09  (Build 5.0.018)
   !            09/30/10  (Build 5.0.021)
   !   Author:  L. Rossman
   !
   !   Various Constants
   !-----------------------------------------------------------------------------
   !------------------
   ! General Constants
   !------------------
   !real(kind=dpc), parameter :: EOFMARK = 0x1A)           ! Use 0x04 for UNIX systems
   !(5.0.021 - LR)
   ! Max. # title lines
   ! Max. # characters in message text
   ! Max. # characters per input line
   ! Max. # characters in file name
   ! Max. items per line of input
   ! Max. # computed hyd. variables
   !real(kind=dpc), parameter :: TRUE = 1)              ! Value for TRUE state
   !real(kind=dpc), parameter :: FALSE = 0)              ! Value for FALSE state
   !real(kind=dpc), parameter :: TRUE = .true.)              ! Value for TRUE state
   !real(kind=dpc), parameter :: FALSE = .false.)              ! Value for FALSE state
   ! NOT APPLICABLE code
   ! Generic large value
   ! Generic small value
   ! Effective zero value            !(5.0.014 - LR)
   ! Missing value code
   ! Value of pi
   ! accel. of gravity in US units
   ! accel of gravity in SI units

   !-----------------------------
   ! Units factor in Manning Eqn.
   !-----------------------------

   !----------------------------------------------
   ! Definition of measureable runoff flow & depth
   !----------------------------------------------
   ! largest file size in bytes
   ! cfs
   ! ft, = 0.03 mm
   ! ft, = 0.05 inches

   !----------------------------------------------------------------------
   ! Minimum flow, depth & volume used to evaluate steady state conditions
   !----------------------------------------------------------------------
   ! ft/sec = 0.001 in/hr
   ! cfs
   ! ft

   !---------------------------------------------------
   ! Minimum depth for reporting non-zero water quality
   !---------------------------------------------------
   ! ft3
   ! ft (= 3 mm)

   !-----------------------------------------------------
   ! Minimum flow depth and area for dynamic wave routing
   !-----------------------------------------------------
   ! cfs

   !---------------------------
   ! Various conversion factors
   !---------------------------

   !---------------------------
   ! Token separator characters
   !---------------------------

   !newly added
END MODULE consts ! ft or ft2
