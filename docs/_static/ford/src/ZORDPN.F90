SUBROUTINE zordpn(Lselca, Lerr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdss_catalog_state, ONLY: CPdate, &
         CPprog
   USE hec_zdssca_state, ONLY: lsort, &
         nopths, &
         jnunit, &
         int32
   USE hec_zdsscm_state, ONLY: ltwcat, &
         ntwpat
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   LOGICAL, INTENT(INOUT) :: Lselca
   LOGICAL, INTENT(INOUT) :: Lerr
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: cdum
   CHARACTER(80) :: cpath
   CHARACTER(8) :: ctag
   INTEGER :: i, idum, npath
   INTEGER(KIND=INT32) :: inumb, ipos
   LOGICAL :: lend, lmatch
   EXTERNAL zrdpat, zselca
   !
   ! End of declarations
   !

   !     Read pathnames from a catalog file, then call ZSELCA,
   !     which will select pathname based on input parameters.

   !     Written by Bill Charley at HEC, 1983.

   !ADD C.ZDSSCA

   !ADD C.ZDSSCC

   !ADD C.ZDSSCM

   IF (LSort) LTwcat = .FALSE.
   IF (LTwcat) THEN
      OPEN(UNIT = 68, FILE="SCRATCHC.CAT", ACCESS="DIRECT", RECL=80, IOSTAT=i)
      !     OPEN (UNIT=68, FILE='U1', ACCESS='DIRECT', RECL=80, IOSTAT=I)
      IF (i/=0) LTwcat = .FALSE.
   END IF

   inumb = 0
   ipos = 0
   NTwpat = 0
   ctag = " "

   NOpths = 0
   REWIND(UNIT=JNunit)
   Loop_1_1: DO
      !     LOOP
      inumb = inumb + 1
      CALL zrdpat(JNunit, ipos, inumb, ctag, cpath, npath, lend)
      IF (lend) EXIT Loop_1_1
      CALL zselca(cpath, npath, ctag, CPprog, CPdate, cdum, cdum, idum, idum, idum, inumb, Lselca, &
            lmatch, .FALSE., Lerr)
      IF (Lerr) EXIT Loop_1_1
      IF (lmatch) NOpths = ipos
   END DO Loop_1_1

   IF (LTwcat) CLOSE(UNIT = 68, STATUS="DELETE")
   !     IF (LTWCAT) CLOSE (UNIT=68)
   LTwcat = .FALSE.
END SUBROUTINE zordpn
