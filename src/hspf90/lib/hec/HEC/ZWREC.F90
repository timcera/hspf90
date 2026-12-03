SUBROUTINE zwrec(Iunit, Irec, Iarray, Nwords, Istat, Jstat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Iunit
   INTEGER(KIND=INT32), INTENT(OUT) :: Irec
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(128) :: Iarray
   INTEGER, INTENT(INOUT) :: Nwords
   INTEGER, INTENT(OUT) :: Istat
   INTEGER, INTENT(OUT) :: Jstat
   !
   ! End of declarations
   !

   !     Write physical record to disk

   !     Written by Bill Charley at HEC, 1984.

   !     INTEGER*6 IARRAY(NWORDS)
   !     INTEGER IARRAY(NWORDS)
   !     INTEGER(INT32) IARRAY(NWORDS)

   !     CHARACTER C1*4, C2*4
   !     EQUIVALENCE (C1,I1), (C2,I2)
   !     COMMON /ZDSSSZ/ IARY2(128)

   !ADD C.ZDSSNZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 10) WRITE(MUnit, 99001) Iunit, Irec
   99001 FORMAT(t3, "=====DSS===Debug: Physical Write;  Unit", i4, "  Record", i8)

   !     Here for standard FORTRAN 77
   Istat = 0
   Jstat = 0
   WRITE(UNIT=Iunit, REC=Irec, IOSTAT=Istat) Iarray

   !     Switch bytes for sun Sparc workstation
   !     DO 40 I=1,NWORDS
   !     I1 = IARRAY(I)
   !     C2(1:1) = C1(4:4)
   !     C2(2:2) = C1(3:3)
   !     C2(3:3) = C1(2:2)
   !     C2(4:4) = C1(1:1)
   !     IARY2(I) = I2
   !40   CONTINUE

   !     MS-DOS and Unix Assembly I-O
   !     IOFSET = (IREC-1) * 512
   !     IOFSET = (IREC-1) * NRECL
   !     CALL SEEKF (IUNIT, 0, IOFSET, IPOS, ISTAT)
   !     IF (ISTAT.NE.0) GO TO 800
   !     IF (IOFSET.LT.30000000) THEN
   !     ISIZE = 508
   !     ELSE
   !     ISIZE = 512
   !     ENDIF
   !     CALL WRITF (IUNIT, IARRAY, ISIZE, ISTAT, NTRANS)
   !     CALL WRITF (IUNIT, IARY2,  ISIZE, ISTAT, NTRANS)
   !     IF ((ISTAT.EQ.0).AND.(NTRANS.NE.ISIZE)) ISTAT = -1
   !     CALL WRITF (IUNIT, IARRAY, NRECL, ISTAT, NTRANS)
   !     IF ((ISTAT.EQ.0).AND.(NTRANS.NE.NRECL)) ISTAT = -1

   !     Here for Harris assembly I-O (15 times faster than F77!)

   !     Calculate the sector number
   !     ISECT = (IREC) * NSECRC

   !     Position to that sector
   !     CALL GIOP (IUNIT,'23,IDUM1,ISECT,ISTAT)
   !     check for an error
   !     IF (ISTAT.NE.0) GO TO 900

   !     Check the status of that position
   !     CALL GIOP (IUNIT,0,IDUM1,IDUM2,ISTAT)
   !     Don't Check for error here - Positioning beyond the
   !     end of file is ok (as long as its not to far)

   !     Request a write
   !     NW = NWORDS * NWPW
   !     CALL GIOP (IUNIT,'04,IARRAY,NW,ISTAT)
   !     IF (ISTAT.NE.0) GO TO 900

   !     Check status of write (and wait unitl completed)
   !     CALL GIOP (IUNIT,0,IDUM1,IDUM2,JSTAT)
   !     ISTAT = JSTAT.AND.'34400000
   !     IF (ISTAT.NE.0) GO TO 900

   !     Error on Write or position
   !900  CONTINUE
   !     RETURN

END SUBROUTINE zwrec
