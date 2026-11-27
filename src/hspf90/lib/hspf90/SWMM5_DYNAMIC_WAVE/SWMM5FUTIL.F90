MODULE swmm5futil
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   REAL(KIND=REAL64), PARAMETER, DIMENSION(2, 10) :: ARRUCF = reshape([43200.0, 1097280.0, 12.0, &
         304.8, 1036800.0, 26334720.0, 1.0, 0.3048, 2.2956E-5, 0.92903E-5, 1.0, 0.02832, 1.0, &
         1.608, 1.0, 1.8, 2.203E-6, 1.0E-6, 43560.0, 3048.0], [2, 10])
   REAL(KIND=REAL64), PARAMETER, DIMENSION(6) :: QCF = [1.0, 448.831, 0.64632, 0.02832, 28.317, &
         2.4466]
   !
   ! Derived Type definitions
   !
   TYPE myoutput
      INTEGER :: datatype
      INTEGER :: index
      INTEGER :: subindex
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: oflow
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: odepth
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: ovolume
      REAL(KIND=REAL64) :: lastdepth
      REAL(KIND=REAL64) :: lastlatflow
      REAL(KIND=REAL64) :: lastvolume
      REAL(KIND=REAL64) :: lastflow
      REAL(KIND=REAL64) :: lastsetting
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: oqual1
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: oqual2
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: oqual3
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: oqual4
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: oqual5
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: oqual6
   END TYPE myoutput
   TYPE mytimeseries
      INTEGER :: datatype
      INTEGER :: tohere
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: odates
      REAL(KIND=REAL64), DIMENSION(:), POINTER :: ovalues
   END TYPE mytimeseries
   !
   ! Local variable declarations
   !
   CHARACTER(6) :: flowfmt
   REAL(KIND=REAL64), ALLOCATABLE, DIMENSION(:) :: linkresults, noderesults, subcatchresults
   TYPE(myoutput), ALLOCATABLE, DIMENSION(:) :: olinks, onodes
   TYPE(mytimeseries), ALLOCATABLE, DIMENSION(:) :: otsers, otserswq
   REAL(KIND=REAL64) :: vcf
   !
   ! End of declarations
   !

   !-----------------------------------------------------------------------------
   !  Unit conversion factors
   !-----------------------------------------------------------------------------
   !kind= 1
   ! !(5.0.010 - LR)
   ! ! RAINFALL (in/hr, mm/hr --> ft/sec)
   ! ! RAINDEPTH (in, mm --> ft)
   ! ! EVAPRATE (in/day, mm/day --> ft/sec)
   ! ! LENGTH (ft, m --> ft)
   ! ! LANDAREA (ac, ha --> ft2)
   ! ! VOLUME (ft3, m3 --> ft3)
   ! ! WINDSPEED (mph, km/hr --> mph)
   ! ! TEMPERATURE (deg F, deg C --> deg F)
   ! ! MASS (lb, kg --> mg)

   !      {!  US      SI
   !      {43200.0,   1097280.0 },         ! RAINFALL (in/hr, mm/hr --> ft/sec)
   !      {12.0,      304.8     },         ! RAINDEPTH (in, mm --> ft)
   !      {1036800.0, 26334720.0},         ! EVAPRATE (in/day, mm/day --> ft/sec)
   !      {1.0,       0.3048    },         ! LENGTH (ft, m --> ft)
   !      {2.2956e-5, 0.92903e-5},         ! LANDAREA (ac, ha --> ft2)
   !      {1.0,       0.02832   },         ! VOLUME (ft3, m3 --> ft3)
   !      {1.0,       1.608     },         ! WINDSPEED (mph, km/hr --> mph)
   !      {1.0,       1.8       },         ! TEMPERATURE (deg F, deg C --> deg F)
   !      {2.203e-6,  1.0e-6    },         ! MASS (lb, kg --> mg)
   !      {43560.0,   3048.0    }          ! GWFLOW (cfs/ac, cms/ha --> ft/sec)   !(5.0.010 - LR)
   !      };

   ! ! GWFLOW (cfs/ac, cms/ha --> ft/sec)   !(5.0.010 - LR)
   ! ! Flow Conversion Factors:
   ! ! cfs, gpm, mgd --> cfs

   !
   !For use in 'statsrpt'
   !

   !
   !For use in output and report
   !
   ! cms, lps, mld --> cfs
   !REAL8
   !REAL8

   !REAL8
   !subscript for conduits, for links
   !Node[i]. or !Link[i].newDepth
   !Node[i].newLatFlow
   !Node[i].newVolume
   !Link[i].newFlow
   !Link[i].setting

CONTAINS !Node[i]. or Link[i].newQual[E_POLLUT]
   FUNCTION ucf(U)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            INT8, &
            REAL64
      !
      !  Input:   u = integer code of quantity being converetd
      !  Output:  returns a units conversion factor
      !  Purpose: computes a conversion factor from SWMM's internal
      !           units to user's units
      !
      USE globals
      !
      ! Function and Dummy argument declarations
      !
      REAL(KIND=REAL64) :: ucf
      INTEGER(KIND=INT8), INTENT(IN) :: U
      !
      ! Local variable declarations
      !
      REAL(KIND=REAL64) :: lucf
      !
      ! End of declarations
      !

      IF (U < FLOW) THEN
         !lUCF = arrUcf(u, UnitSystem)
         lucf = ARRUCF(UNitsystem, U)
      ELSE
         lucf = QCF(FLowunits)
      END IF
      ucf = lucf
   END FUNCTION ucf


   !
   !!=============================================================================
   !
   FUNCTION redim(Array)
      USE, INTRINSIC :: iso_fortran_env, ONLY: &
            REAL64
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: redim
      REAL(KIND=REAL64), POINTER, DIMENSION(:) :: Array
      !
      ! Local variable declarations
      !
      INTEGER :: lstat, prevsize
      REAL(KIND=REAL64), ALLOCATABLE, DIMENSION(:) :: tmp_arr
      !
      ! End of declarations
      !
      prevsize = size(Array, 1)

      ALLOCATE(tmp_arr(2 * prevsize), stat=lstat)
      IF (lstat/=0) THEN
         redim = lstat
         RETURN
      END IF
      tmp_arr(1:prevsize) = Array

      DEALLOCATE(Array)
      ALLOCATE(Array(size(tmp_arr, 1)), stat=lstat)
      IF (lstat/=0) THEN
         redim = lstat
         RETURN
      END IF

      Array = tmp_arr
      redim = 0
   END FUNCTION redim


   FUNCTION redimreal(Array)
      !
      ! Function and Dummy argument declarations
      !
      INTEGER :: redimreal
      REAL, POINTER, DIMENSION(:) :: Array
      !
      ! Local variable declarations
      !
      INTEGER :: lstat, prevsize
      REAL, ALLOCATABLE, DIMENSION(:) :: tmp_arr
      !
      ! End of declarations
      !
      prevsize = size(Array, 1)

      ALLOCATE(tmp_arr(2 * prevsize), stat=lstat)
      IF (lstat/=0) THEN
         redimreal = lstat
         RETURN
      END IF
      tmp_arr(1:prevsize) = Array

      DEALLOCATE(Array)
      ALLOCATE(Array(size(tmp_arr, 1)), stat=lstat)
      IF (lstat/=0) THEN
         redimreal = lstat
         RETURN
      END IF

      Array = tmp_arr
      redimreal = 0
   END FUNCTION redimreal

END MODULE swmm5futil
