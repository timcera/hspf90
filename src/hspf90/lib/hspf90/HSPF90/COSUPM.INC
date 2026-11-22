!     parameter for size of in memory OSUP file
!     calculated as MAXOPN+ 10 (max exgroups)+ 10 (max ingroups)+ 1 (runinfo)
INTEGER :: maxosp
PARAMETER(maxosp=1021)

!     in memory common block for OSUP file
COMMON/cosupm/osupm
INTEGER :: osupm(11, maxosp)
