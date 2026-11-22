SUBROUTINE zwlock(Ifltab, Cact, Istat)
   USE iso_fortran_env, ONLY:INT32
   IMPLICIT NONE
   INCLUDE 'ZDSSKZ.H'
   INCLUDE 'ZDSSLZ.H'
   INCLUDE 'ZDSSCZ.H'
   INCLUDE 'ZDSSNZ.H'
   INCLUDE 'ZDSSIZ.H'
   INCLUDE 'ZDSSBZ.H'
   INCLUDE 'ZDSSMZ.H'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(IN) :: Cact
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   INTEGER :: i, ifsize, j, nadd, nlock
   INTEGER(KIND=INT32) :: jrec
   EXTERNAL zbdump, zgetad, zgtrec, zptrec
   !
   ! End of declarations
   !

   !     Set the (opened) file in an exclusive lock or
   !     write lock state.  In this state, no one else may
   !     access the file.  The write lock is the exclusive lock
   !     plus the permenant record and the hash table (if it fits)
   !     remains in memory, and no records are specifically
   !     flushed to the disk until the write lock is set to "OFF",
   !     or the file is closed.  In the event of a crash or abort,
   !     the file MUST be squeezed, because the pointer tables may
   !     not have been updated.

   !     CACT is a character string that describes the action to take.
   !     The three possible actions are:
   !        "ON"  - Locks the file and keeps pointers in memory.
   !        "EXCLUSIVE" - Just locks the file (disk is updated after
   !                      every write).
   !        "OFF"  - Flushes pointers and buffers to disk, and unlock
   !                 the file (applies to both "ON" and "EXCLUSIVE").

   !     INTEGER*6 IFLTAB(*), NADD, IFSIZE, ISIZE
   !     INTEGER(INT32) IFLTAB(*), NADD, IFSIZE, ISIZE

   !ADD C.ZDSSKZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSBZ

   !ADD C.ZDSSMZ

   !     Be sure that we have no more than two records locked at this time
   !     (from other file(s))
   nlock = 0
   DO i = 1, MXBUFF
      IF (LOckbf(i)) nlock = nlock + 1
   END DO

   IF (j <= 2) THEN
      !     Write to the file a flag indicating Write Lock on,
      !     in case there is an abort, we will know the file size is unknown!!
      ifsize = Ifltab(KFsize)
      Ifltab(KFsize) = -1357
      nadd = 1
      CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .FALSE.)
      CALL zbdump(Ifltab, 1)
      Ifltab(KFsize) = ifsize
      !     Now lock records 1 and 2
      nadd = 1
      CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .TRUE.)
      LOckbf(JBuff) = .TRUE.
      jrec = 2
      CALL zgetad(nadd, jrec, 1)
      CALL zgtrec(Ifltab, INfo, 1, nadd, .TRUE.)
      LOckbf(JBuff) = .TRUE.
      Ifltab(KWlock) = 1
   END IF

   !     ENDIF
   !     IF (MLEVEL.GE.12) WRITE (MUNIT,20) IFLTAB(KUNIT), CPATH(1:NPATH),
   !    * NIHEAD, NCHEAD, NUHEAD, NDATA
   !20   FORMAT (/,T10,'-----DSS---Debug: Enter ZNWRIT,  Unit:',I4,/,
   !    * /,T12,'Pathname: ',A,/,T12,'NIHEAD:',I5,', NCHEAD:',I5,
   !    * ', NUHEAD:',I5,', NDATA:',I5)

   !     IF (MLEVEL.GE.12) WRITE (MUNIT,820)
   !820  FORMAT (T8,'-----DSS---Debug: EXIT ZNWRIT')
END SUBROUTINE zwlock
