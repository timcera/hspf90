SUBROUTINE zsetpr(Ifltab, Cflg, Cstr, Inumb)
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
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(IN) :: Cflg
   CHARACTER(*) :: Cstr
   INTEGER(KIND=INT32), INTENT(IN) :: Inumb
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: cflag
   INTEGER(KIND=INT32) :: iadd
   EXTERNAL zmultu, zptrec
   !
   ! End of declarations
   !

   !     Sets Items in the Permanent section of a DSS file
   !     This routine is to be called only by DSSUTL and
   !     internal DSS subroutines

   !     Written by Bill Charley at HEC, January 1990.

   !     INTEGER*6 IFLTAB(*), IADD

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSTS

   !ADD C.ZDSSMZ

   cflag = Cflg
   IF (MLevel >= 12) WRITE(MUnit, 99001) cflag
   99001 FORMAT(t2, "-----DSS---Debug:  Enter ZSETPR;  Flag: ", a)

   !     Loc file and get the root section
   CALL zmultu(Ifltab, .TRUE.)

   IF (cflag/="SEQN") GOTO 100
   Ifltab(KSeqno) = Inumb

   !     Store new information
   iadd = 1
   CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, iadd, .FALSE.)

   !     Dump buffers and unlock file
   100 CALL zmultu(Ifltab, .FALSE.)

END SUBROUTINE zsetpr
