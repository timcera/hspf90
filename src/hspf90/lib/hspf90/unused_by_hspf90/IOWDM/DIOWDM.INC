!
!     time-series arrays, sizes, and pointers
!     MXVAL  - maximum number of values in VAL
!     DATES  - date array
!              (_,1) - starting date of time-series array
!              (_,2) - next date to be added to time-series array
!              (_,3) - ending date of time-series array
!     IPT    - pointer to last value in time-series array VAL
!     IPTN   - pointer for next expected position in array VAL
!     KTREC  - number of input records processed
!     KTERR  - number of invalid records processed
!     TSSTEP - time step of data being processed
!     TUNITS - time units of data being processed
!     DTOVWR - data overwrite flag
!              0 - don't overwrite data
!              1 - ok to overwrite existing data
!     QFLAG  - quality flag of data being processed
!              application specific, usually 0
!              if QFLAG = -1, quality codes are in valq
!     VAL    - array containing time series data
!     VALQ   - array containing quality code for time series val
!              not used if QFLAG >= 0
