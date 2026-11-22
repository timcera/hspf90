!     SECTION CTSDES:
!     SPECIAL COMMON SCRTCH
COMMON/scrtch/filesz, tdfrec, tdlrec, freesp, tdds, totds, fds, reclg, &
   tlblsz, tdsize, tsstyp, dummy, dumx
INTEGER :: filesz, tdfrec, tdlrec, freesp, tdds, totds, fds, reclg, &
           tlblsz, tdsize, tsstyp, dummy, dumx(4)

INTEGER :: asvec(2)
REAL :: tssdes(12)
EQUIVALENCE(filesz, tssdes(1)), (filesz, asvec(1))
