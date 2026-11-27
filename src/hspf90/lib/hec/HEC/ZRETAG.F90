SUBROUTINE zretag(Ifltab, Cpath, Npath, Ctag, Lfound)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssnz_state
   USE hec_zdssiz_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   CHARACTER(*), INTENT(IN) :: Ctag
   LOGICAL, INTENT(INOUT) :: Lfound
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: ct
   INTEGER :: i, ndata, nhead, np
   INTEGER(KIND=INT32) :: iadd
   EXTERNAL chrhol, zcheck, zerror, zgtrec, zmultu, zptrec
   !
   ! End of declarations
   !

   !     Retags a record in a DSS file with tag CTAG.
   !     (similar to a rename)

   !     Written by Bill Charley at HEC, 1989.

   !     INTEGER*6 IFLTAB(*), IADD

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 12) WRITE(MUnit, 99001) Ifltab(KUnit)
   99001 FORMAT(t8, "-----DSS---Debug:  Enter ZRETAG;  Unit:", i4)

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZRETAG", 0, Ifltab(1), " ", 0, " ", 0)

   !     Lock file for multiple User Access
   CALL zmultu(Ifltab, .TRUE.)

   ct = Ctag

   !     Fin the pahtname bin block location
   CALL zcheck(Ifltab, Cpath, Npath, nhead, ndata, Lfound)

   IF (Lfound) THEN

      !     Change the tag in the pathname bin
      NPpwrd = (Npath - 1) / NCpw + 1
      CALL chrhol(ct, 1, NTagc, IPnbin(JPnbin + NPpwrd + KBtag), 1)
      i = Ifltab(KBnsiz)
      CALL zptrec(Ifltab, IPnbin, i, IPbadd, .FALSE.)

      !     Get the record information area
      iadd = IPnbin(JPnbin + NPpwrd + KBainf)
      CALL zgtrec(Ifltab, INfo, NInfo + NPpwrd, iadd, .FALSE.)

      !     Double Check that this is the correct pathname
      IF (Npath/=INfo(KInpat)) THEN

         np = INfo(KInpat)
         CALL zerror(Ifltab, 11, "ZRETAG", np, iadd, Cpath, Npath, " ", np)
         RETURN
      ELSE

         !     Change the tag in the record information block
         CALL chrhol(ct, 1, NTagc, INfo(NPpwrd + KItag), 1)
         CALL zptrec(Ifltab, INfo, NInfo + NPpwrd, iadd, .FALSE.)

         !     Write informative message

         IF (MLevel >= 4) WRITE(MUnit, 99002) ct, Cpath(1:Npath)
         99002 FORMAT(1X, "----DSS--ZRETAG:  ", a, 2X, a)
      END IF

   ELSE

      !     That record was not found!
      IF (MLevel >= 2) WRITE(MUnit, 99003) Cpath(1:Npath)
      99003 FORMAT(" ----DSS--ZRETAG; Record Not Found: ", a)

   END IF

   !     Release Multiple User Acess and dump buffer
   CALL zmultu(Ifltab, .FALSE.)

   IF (MLevel >= 12) WRITE(MUnit, 99004)
   99004 FORMAT(t8, "-----DSS---Debug:  Exit  ZRETAG")

   RETURN

END SUBROUTINE zretag
