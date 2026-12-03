SUBROUTINE zmultu(Ifltab, Lock)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kunit, &
         kmult, &
         kperm, &
         klock
   USE hec_zdssnz_state, ONLY: nperm
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   LOGICAL, INTENT(INOUT) :: Lock
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: iadd
   INTEGER :: iunit
   EXTERNAL zbdump, zgtrec
   !
   ! End of declarations
   !

   !     ZMULTU takes care of all multiple user access
   !     and loads in the permanent section of the file,
   !     when called to lock the file for a write request.
   !     It also dumps changed buffers to disk when and
   !     unlock request is made.

   !     This routine is always called at the beginning
   !     and end of every change to the DSS file.

   !     **** THIS ROUTINE IS SYSTEM DEPENDENT *****

   !     LOCK IS A FLAG TO INDICATE IF THE OPERATION IS
   !     TO BEGIN LOCK, OR HAS BEEN COMPLETED

   !         LOCK = TRUE, BEGIN WRITE REQUEST
   !         LOCK = FALSE, WRITE COMPLETE

   !     IF IFLTAB(KMULT) = 1, THIS IS A MULTIPLE USER ACCESS FILE
   !     IF IFLTAB(KMULT) = 2, THIS NOT IS A MULTIPLE USER ACCESS FILE

   !     IF IFLTAB(KLOCK) = 1, The file is currently not locked
   !     IF IFLTAB(KLOCK) = 2, The file is currently locked

   !     Written by Art Pabst at HEC, 1984.

   !     INTEGER*6 IFLTAB(*), IADD
   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSMZ

   iunit = Ifltab(KUnit)
   IF (MLevel >= 10) WRITE(MUnit, 99001) iunit, Ifltab(KMult), Ifltab(KLock), Lock
   99001 FORMAT(t5, "----DSS--- DEBUG:  Enter ZMULTU;  Unit:", i4, /, t12, "KMULT:", i3, &
         ",  KLOCK:", i3, "  LOCK: ", l1)

   !     CHECK THAT THIS IS A MULTIPLE USER ACCESS FILE
   IF (Ifltab(KMult) == 1) THEN

      IF (.NOT.(Lock)) THEN

         !     Unlock the file.
         !     First dump all buffers to disk
         IF (MLevel >= 10) WRITE(MUnit, *) "---DSS:  ZMULTU:  Dump Buffs"
         CALL zbdump(Ifltab, 1)

         IF (Ifltab(KLock) == 2) THEN
            !     On Unix be sure buffers are written to disk (with sync)
            !     CALL SYNCF(IFLTAB(KHANDL), IERR)

            !     CALL FLLKOF ( IUNIT, IERR)
            !     CALL LOCKF (IFLTAB(KHANDL), .FALSE., IERR)
            !     CALL LOCKF (IFLTAB(KHANDL), 1, IBYTE, ISIZE, IERR)
            Ifltab(KLock) = 1
            IF (MLevel >= 10) WRITE(MUnit, *) "---DSS:  File Unlocked"
            !     IF ((IERR.NE.0).AND.(MLEVEL.GE.1)) THEN
            !     WRITE ( MUNIT, 80) IUNIT, IERR
            !80   FORMAT (' ---DSS - Caution:  Unable to unlock DSS file'
            !    * ' for multiple user access.',/,'  Unit:',I4,'  Code:',I5)
            !     ENDIF
         END IF

         !     If the file has already been locked, ignore this request
         !     (this allows a smart program to lock and save buffers
         !     before ZWRITE does)
      ELSE IF (Ifltab(KLock)/=2) THEN
         !     CALL FLLKON ( IUNIT, 1, IERR)
         !     CALL LOCKF (IFLTAB(KHANDL), .TRUE., IERR)
         !     IBYTE = 0
         !     ISIZE = IFLTAB(KFSIZE) * 4
         !     ICOUNT = 0
         !30   CONTINUE
         !     CALL LOCKF (IFLTAB(KHANDL), 0, IBYTE, ISIZE, IERR)

         !     Wait for file access on DOS (networked file)
         !     IF (IERR.EQ.33) THEN
         !     ICOUNT = ICOUNT + 1
         !     IF (ICOUNT.GE.100) THEN
         !     WRITE (MUNIT, 35)
         !35   FORMAT (/,' ---DSS--- ERROR:  Unable to Access Locked DSS File',/)
         !     GO TO 37
         !     ENDIF
         !     I = MOD (ICOUNT, 25)
         !     IF ((I.EQ.0).AND.(MLEVEL.GE.2)) WRITE (MUNIT, 36)
         !36   FORMAT (' ---DSS--- Waiting for file access...')
         !     CALL WAITS (0.10)
         !     GO TO 30
         !     ENDIF

         Ifltab(KLock) = 2
         IF (MLevel >= 10) WRITE(MUnit, *) "---DSS:  File Locked"
         !37   CONTINUE

         !     TEST FOR A PROPER LOCK (FLLKON WILL WAIT
         !     IF THE FILE IS ALREADY LOCKED)
         !     IF (IERR.EQ.1) THEN
         !     WRITE ( MUNIT, 40) IUNIT
         !40   FORMAT (//,' ***** DSS ERROR ******',/
         !    * ' SHARED ACCESS ATTEMPT ON FILE WITHOUT SHARED ASSIGN',/,
         !    * ' EITHER A NON-SHARED ASSIGN WAS USED, OR THE SYSTEM HAS ',
         !    * /,' NOT BE SET TO USE SHARED FILE CAPABILITY',/
         !    * ' UNIT =',I7,//)
         !     CALL ZABORT (IFLTAB, 200, 'ZMULTU', IUNIT, IFLTAB(KLOCK),
         !    * 'No shared access')
         !     ELSE IF (IERR.NE.0) THEN
         !     IF (IERR.NE.0) THEN
         !     WRITE ( MUNIT, 60) IUNIT, IERR
         !60   FORMAT (//,' ***** DSS ERROR *****',/
         !    * ' UNABLE TO LOCK FILE FOR MULTIPLE USER ACCESS',/,
         !    * ' UNIT = ',I4,'  ERROR CODE = ',I6)
         !     CALL ZABORT (IFLTAB, 210, 'ZMULTU', IUNIT, IFLTAB(KLOCK),
         !    * 'Can not lock file')
         !     ENDIF

         !     Read the permanent section of the file (Always!)
         !     On Multiple users systems, be sure this is a
         !     phyical read (not just a buffer in memory)!!
         !     (ZBDUMP will clear all buffers)
         IF (MLevel >= 10) WRITE(MUnit, *) "---DSS:  ZMULTU:  Read Perm"
         CALL zbdump(Ifltab, 1)
         iadd = 1
         CALL zgtrec(Ifltab, Ifltab(KPerm), NPerm, iadd, .TRUE.)

      END IF

   ELSE IF (Lock) THEN
      IF (Ifltab(KLock)/=2) THEN
         Ifltab(KLock) = 2

         !     Read the permanent section of the file (Always!)
         IF (MLevel >= 10) WRITE(MUnit, *) "---DSS:  ZMULTU:  Read Perm"
         iadd = 1
         CALL zgtrec(Ifltab, Ifltab(KPerm), NPerm, iadd, .TRUE.)
      END IF

   ELSE
      IF (MLevel >= 10) WRITE(MUnit, *) "---DSS:  ZMULTU:  Dump Buffs"
      CALL zbdump(Ifltab, 1)
      Ifltab(KLock) = 1

   END IF

   IF (MLevel >= 10) WRITE(MUnit, 99002) iunit, Ifltab(KMult), Ifltab(KLock), Lock
   99002 FORMAT(t5, "----DSS--- DEBUG:  Exit ZMULTU;  Unit:", i4, /, t12, "KMULT:", i3, &
         ",  KLOCK:" &
         , &
         i3, "  LOCK: ", l1)

END SUBROUTINE zmultu
