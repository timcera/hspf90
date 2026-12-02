SUBROUTINE zsqprm(Iftold, Iftnew, Lretag)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssnz_state
   USE hec_zdssiz_state
   USE hec_zdssts_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Iftold
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Iftnew
   LOGICAL, INTENT(INOUT) :: Lretag
   !
   ! Local variable declarations
   !
   CHARACTER(10) :: cscrat
   INTEGER :: i, jsize
   INTEGER(KIND=INT32) :: iadd
   EXTERNAL chrhol, holchr, zgtrec, zptrec
   !
   ! End of declarations
   !

   !     Copies DSS file attributes to a new DSS file for a squeeze
   !     This routine is to be called only by DSSUTL and is
   !     called only after the new file has been opened.
   !     The new DSS file is assumed to be locked

   !     Written by Bill Charley at HEC, January 1990.

   !     INTEGER*6 IFTOLD(*), IFTNEW(*), IADD

   !     INTEGER IFTOLD(*), IFTNEW(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSTS

   !ADD C.ZDSSMZ

   IF (MLevel >= 12) WRITE(MUnit, 99001)
   99001 FORMAT(t8, "-----DSS---Debug:  Enter ZSQPRM")

   !     Copy information

   !     Copy tag sequence number
   IF (.NOT.Lretag) Iftnew(KSeqno) = Iftold(KNrecs)

   !     Copy creation date
   cscrat = " "
   CALL holchr(Iftold(KCreat), 1, NDatec, cscrat, 1)
   CALL chrhol(cscrat, 1, NDatec, Iftnew(KCreat), 1)

   !     Copy tag information
   DO i = 1, 16
      Iftnew(KTags + i - 1) = Iftold(KTags + i - 1)
   END DO

   !     Copy irregular time-seires block size information
   Iftnew(KItsin) = Iftold(KItsin)
   Iftnew(KItsda) = Iftold(KItsda)
   Iftnew(KItsmo) = Iftold(KItsmo)
   Iftnew(KItsye) = Iftold(KItsye)
   Iftnew(KItsde) = Iftold(KItsde)
   Iftnew(KItsce) = Iftold(KItsce)

   !     Copy data compression information
   IF (Iftold(KCompn) > 0) THEN
      jsize = Iftold(KCompn)
      IF (jsize <= KLBUFF) THEN
         CALL zgtrec(Iftold, ilbuff, jsize, Iftold(KCompi), .FALSE.)
         Iftnew(KCompi) = Iftnew(KFsize)
         Iftnew(KBsadd) = Iftnew(KFsize)
         Iftnew(KCompn) = jsize
         CALL zptrec(Iftnew, ilbuff, jsize, Iftnew(KCompi), .FALSE.)
         Iftnew(KFsize) = Iftnew(KFsize) + Iftnew(KCompn)
      END IF
   END IF

   !     Zero out the tag-hash table address (so a new one will be made)
   Iftnew(KTagbk) = 0

   !     Store new information
   iadd = 1
   CALL zptrec(Iftnew, Iftnew(KPerm), NPerm, iadd, .FALSE.)

END SUBROUTINE zsqprm
