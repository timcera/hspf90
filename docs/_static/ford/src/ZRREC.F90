SUBROUTINE zrrec(Iunit, Irec, Iarray, Nwords, Istat, Jstat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Nwords
   INTEGER, INTENT(OUT) :: Iunit
   INTEGER(KIND=INT32), INTENT(OUT) :: Irec
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(Nwords) :: Iarray
   INTEGER, INTENT(OUT) :: Istat
   INTEGER, INTENT(OUT) :: Jstat
   !
   ! End of declarations
   !

   !     Reads physical record from disk

   !     Written by Bill Charley at HEC, 1984.

   !     INTEGER*6 IARRAY(NWORDS)
   !     INTEGER IARRAY(NWORDS)

   !     CHARACTER C1*4, C2*4
   !     EQUIVALENCE (C1,I1), (C2,I2)
   !     COMMON /ZDSSSZ/ IARY2(128)

   !ADD C.ZDSSNZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 10) WRITE(MUnit, 99001) Iunit, Irec
   !     WRITE (MUNIT, 20) IUNIT, IREC
   99001 FORMAT(t3, "+++++DSS+++Debug: Physical  Read;  Unit", i4, "  Record", i8)

   !     Here for standard FORTRAN 77
   Istat = 0
   Jstat = 0
   READ(UNIT=Iunit, REC=Irec, IOSTAT=Istat) Iarray
   IF (Istat == 922) Istat = -1

   !     MS-DOS and Unix Assembly I-O
   !     IOFSET = (IREC-1) * 512
   !     IOFSET = (IREC-1) * NRECL
   !     ICOUNT = 0
   !40   CONTINUE
   !     CALL SEEKF (IUNIT, 0, IOFSET, IPOS, ISTAT)
   !     IF (ISTAT.EQ.5) GO TO 840
   !     IF (ISTAT.NE.0) GO TO 800
   !     CALL READF (IUNIT, IARRAY, 508, ISTAT, NTRANS)
   !     CALL READF (IUNIT, IARY2,  508, ISTAT, NTRANS)
   !     IF (ISTAT.EQ.5) GO TO 840
   !     IF ((ISTAT.EQ.0).AND.(NTRANS.NE.508)) ISTAT = -1
   !     CALL READF (IUNIT, IARRAY, NRECL, ISTAT, NTRANS)
   !     IF ((ISTAT.EQ.0).AND.(NTRANS.NE.NRECL)) ISTAT = -1

   !     Switch bytes for sun Sparc workstation
   !     DO 40 I=1,NWORDS
   !     I1 = IARY2(I)
   !     C2(1:1) = C1(4:4)
   !     C2(2:2) = C1(3:3)
   !     C2(3:3) = C1(2:2)
   !     C2(4:4) = C1(1:1)
   !     IARRAY(I) = I2
   !40   CONTINUE

   !     Here for Harris assembly I-O (15 times faster than F77!)

   !     Calculate the sector number
   !     ISECT = (IREC) * NSECRC

   !     Position to that sector
   !     CALL GIOP (IUNIT,'23,IDUM1,ISECT,ISTAT)
   !     Check for an error
   !     IF (ISTAT.NE.0) GO TO 920

   !     Check the status of that position
   !     CALL GIOP (IUNIT,0,IDUM1,IDUM2,JSTAT)
   !     ISTAT = JSTAT.AND.'34400000
   !     IF (ISTAT.NE.0) GO TO 900

   !     Request a read
   !     NW = NWORDS * NWPW
   !     CALL GIOP (IUNIT,'03,IARRAY,NW,ISTAT)
   !     IF (ISTAT.NE.0) GO TO 920

   !     Check the status of the read (and wait until completed)
   !     CALL GIOP (IUNIT,0,IDUM1,IDUM2,JSTAT)
   !     ISTAT = JSTAT.AND.'34400000
   !     IF (ISTAT.NE.0) GO TO 900

   !     Wait for file access on DOS (networked file)
   !840  CONTINUE
   !     ICOUNT = ICOUNT + 1
   !     IF (ICOUNT.GE.100) THEN
   !     WRITE (MUNIT, 850)
   !850  FORMAT (/,' ---DSS--- ERROR:  Unable to Access Locked DSS File',/)
   !     GO TO 800
   !     ENDIF
   !     I = MOD (ICOUNT, 25)
   !     IF ((I.EQ.0).AND.(MLEVEL.GE.2)) WRITE (MUNIT, 860)
   !860  FORMAT (' ---DSS--- Waiting for file access...')
   !     CALL WAITS (0.10)
   !     GO TO 40

   !     Error on Read or position
   !900  CONTINUE

   !     KSTAT = ISTAT.AND.'10000000
   !     IF (KSTAT.NE.0) ISTAT = -2

   !920  CONTINUE
   !     RETURN

END SUBROUTINE zrrec
