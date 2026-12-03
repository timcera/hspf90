!     SUBROUTINE ZCLOS6 ( IFLTAB)

SUBROUTINE zclose(Ifltab)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_word_state, ONLY: IWord
   USE hec_zdsskz_state, ONLY: kunit, &
         knrecs, &
         kfsize, &
         kdead, &
         kbnsiz, &
         key3, &
         khused, &
         khandl
   USE hec_zdssbz_state, ONLY: mxbuff, &
         jbunit, &
         lockbf
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   !
   ! Local variable declarations
   !
   REAL :: bytesk, dead, deads, filsiz, pointu, x
   CHARACTER(64) :: cscrat
   INTEGER :: i, ihandl, iunit, nname
   INTEGER(KIND=INT32) :: ilarge
   EXTERNAL chrlnb, zinqir, zmultu
   !
   ! End of declarations
   !

   !     Close file, then print file status

   !     Written by Bill Charley at HEC, 1988.

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSBZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit)
   99001 FORMAT(t6, "-----DSS---Debug:  Enter ZCLOSE;  Unit:", i4)

   iunit = Ifltab(KUnit)
   ihandl = Ifltab(KHandl)

   !     If this file was set in a lock write mode, release the locks,
   !     then dump the buffers
   DO i = 1, MXBUFF
      IF (JBunit(i) == ihandl) LOckbf(i) = .FALSE.
   END DO

   !     Be sure the buffer area is cleared and
   !     release any multiple user access
   CALL zmultu(Ifltab, .FALSE.)

   !     Get the file name
   cscrat = " "
   CALL zinqir(Ifltab, "NAME", cscrat, ilarge)
   CALL chrlnb(cscrat, nname)

   !     Informative File Status Message:

   !     Compute the file size
   filsiz = real(Ifltab(KFsize)) - 1.0
   filsiz = filsiz * (512.0 / 508.0)
   !     Compute the size in kilobytes
   bytesk = filsiz * float(IWord(2)) / 1000.0
   !     Compute the amount of dead space
   dead = float(Ifltab(KDead))
   deads = (dead / filsiz) * 100.0

   !     Compute a pointer effiency
   IF ((Ifltab(KBnsiz) > 0) .AND. (Ifltab(KHused) > 0)) THEN
      x = 3.5 * (float(Ifltab(KBnsiz)) / 112.0)
      pointu = float(Ifltab(KNrecs)) / (float(Ifltab(KHused)) * x)
      IF (pointu < 0.01) pointu = 0.01
   ELSE
      pointu = 0.0
   END IF

   IF (MLevel >= 1) WRITE(MUnit, 99002) iunit, cscrat(1:nname), pointu, Ifltab(KNrecs), bytesk, &
         deads
   99002 FORMAT(t5, "-----DSS---ZCLOSE Unit:", i4, ",   File: ", a, /, t16, &
         "Pointer Utilization:", &
         f6.2, /, t16, "Number of Records:", i7, /, t16, "File Size:", f9.1, 2X, "Kbytes", /, &
         t16, "Percent Inactive: ", f5.1)

   !     Close the file
   CLOSE(UNIT = iunit)
   !     CALL CLOSF (IHANDL, ISTAT)
   !     CALL GIOPSW (IUNIT, '14, ISTAT)

   !     Clear the main array
   DO i = 1, KEy3
      Ifltab(i) = 0
   END DO

   IF (MLevel >= 11) WRITE(MUnit, 99003)
   99003 FORMAT(t6, "-----DSS---Debug:  Exit  ZCLOSE")

END SUBROUTINE zclose
