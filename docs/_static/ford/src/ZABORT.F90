SUBROUTINE zabort(Ifltab, Ierr, Csub, Jerr, Iadd, Ccomet)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsscz_state, ONLY: ckpath
   USE hec_zdssmz_state, ONLY: munit
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(INOUT) :: Ierr
   CHARACTER(*), INTENT(IN) :: Csub
   INTEGER, INTENT(INOUT) :: Jerr
   INTEGER(KIND=INT32), INTENT(INOUT) :: Iadd
   CHARACTER(*) :: Ccomet
   !
   ! Local variable declarations
   !
   INTEGER :: n
   EXTERNAL chrlnb, hec_abort
   !
   ! End of declarations
   !

   !     Records abort messages
   !     On Harris records errors at the end of file SYST*DSS6-ERR

   !     Written by Bill Charley at HEC, 1989

   !     Error Codes:
   !        10 - Pointer or address array incorrect
   !        11 - Pointer or address array incorrect (Wrong Pathname)
   !        20 - Illegal Unit number
   !        30 - Error on Physical Read
   !        40 - Error on Physical Write
   !        41 - Disk Space Exceeded
   !        50 - Corrupt IFLTAB array (Keys don't match)
   !        60 - Incomplete Buffered write
   !        70 - DSS File Not Opened
   !       100 - Illegal KTABLE vaiable (IFLTAB Corrupt)
   !       110 - Illegal Number of Characters per Machine word Set
   !       120 - Time-series header length too small
   !       130 - Excess write on read only file errors
   !       200 - Unable to make shared assignment
   !       210 - Unable to lock file
   !       220 - Unalbe to unlock file
   !       300 - Uncompatiable Versions
   !       310 - Data Compression Used in old code
   !       320 - Insufficient Header Space in ZWRBUF
   !       330 - Insufficient Data Space in ZWRBUF

   !     INTEGER*6 IFLTAB(*), IADD

   !     INTEGER IFLTAB(*)
   !     INTEGER IQ(3), IA(3)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSMZ

   !     INTEGER ILINE(44), IB(6)
   !     CHARACTER CLINE*132, CA*8, CPRO*18
   !     EQUIVALENCE (ILINE, CLINE), (IA,CA)

   WRITE(MUnit, 99001) Ierr, Csub
   99001 FORMAT(" Error Code", i5, ",  occurring in subroutine ", a)

   CALL chrlnb(CKpath, n)
   IF (n == 0) n = 1
   WRITE(MUnit, 99002) CKpath(1:n)
   99002 FORMAT(" Last Pathname Accessed: ", a)

   !     Assign file.  If it does not exist, don't record message

   !     IW=0
   !     CALL ATOTA (8H0000SYST,IQ,8)
   !     CALL ATOTA (8HDSS6-ERR,IA,8)
   !40   CALL ASSIGG(143,IQ,IA,0,IRR)
   !     IF (IRR.EQ.0) THEN
   !     OK GO ON
   !     ELSE IF (IRR.EQ.10) THEN
   !     HERE FOR BUSY FILE
   !     WAIT 24 TICKS = .2 SEC
   !     CALL WAIT(24,0,KLM)
   !     IW=IW+1
   !     IF IT TAKES MORE THAN 4 SEC GIVE UP
   !     IF(IW.GE.20) GO TO 100
   !     GO TO 40
   !     ELSE
   !     HERE FOR SOME OTHER ERROR--  FILE NOT PRESENT,ETC
   !     GO TO 100
   !     ENDIF

   !     Get pertaint information
   !     CLINE = ' '
   !     CALL WHEN (CLINE, CLINE(9:))
   !     IUNIT = IFLTAB(KUNIT)
   !     CALL GETNAM (IUNIT, CLINE(19:), ISTAT)
   !     CLINE(38:) = CSUB
   !     WRITE (CLINE(45:),'(I4,I9,I10)') IERR, JERR, IADD

   !     Get the name of the Program
   !     CALL PCALOC ('P/NAME ',IPLOC)
   !     DO 60 I=1,4
   !60   CALL GETPCA (IPLOC+I-1, IB(I))
   !     CALL TATOA (IB(3),IA,8)
   !     CPRO(1:9)=CA(1:8)//'*'
   !     CALL TATOA(IB,IA,8)
   !     CPRO(10:17)=CA(1:8)

   !     CLINE(70:) = CPRO
   !     CLINE(90:) = CCOMET

   !     DO A FAST OPEN (IE NO DISK ACCESS TO UPDATE LW DATE)

   !     CALL FOPEN (143,ISTAT)
   !     CALL WIND (143)
   !     CALL GIOPLW (143,'02,ILINE,44,ISTAT)
   !     CALL GIOPSW (143, '14, ISTAT)

   !100  CONTINUE
   CALL hec_abort

END SUBROUTINE zabort
