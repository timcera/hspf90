!     parameter for size of in memory timeseries instruction file
INTEGER :: maxtsf
PARAMETER(maxtsf=250000)

!     in memory common block for timeseries instruction file
COMMON/ctsgpm/tsgpm
INTEGER :: tsgpm(220, maxtsf)

!     updated 12/6/2004 jlk&pbd
!       instruction size changed from 200 to 220 to
!       store information needed to allow MFACT changes
!       during execution of run
