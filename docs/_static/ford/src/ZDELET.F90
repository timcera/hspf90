!     SUBROUTINE ZDELE6 ( IFLTAB, CPATH, NPATH, LFOUND)

SUBROUTINE zdelet(Ifltab, Cpath, Npath, Lfound)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kunit, &
         kperm, &
         knrecs, &
         kdead, &
         kbnsiz, &
         klpatl, &
         kbstat, &
         kbainf, &
         kistat, &
         kinpat, &
         kipath
   USE hec_zdssnz_state, ONLY: nperm, &
         ninfo, &
         ncmw, &
         ncpw
   USE hec_zdssiz_state, ONLY: ipbadd, &
         ipnbin, &
         info, &
         jpnbin, &
         nppwrd, &
         npmwrd, &
         irenam
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   LOGICAL, INTENT(INOUT) :: Lfound
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: ctpath
   INTEGER :: i, ndata, nhead, np
   INTEGER(KIND=INT32) :: iadd
   EXTERNAL hol2ch, zcheck, zerror, zgtrec, zmultu, zptrec
   !
   ! End of declarations
   !

   !     Deletes records from a DSS file by flagging a status
   !     cell in both the pathname bin and the data area.  The
   !     data is not really deleted after this call and may be
   !     recovered by ZRECOV.  The data is physically removed
   !     on a squeeze by DSSUTL

   !     Written by Bill Charley at HEC, 1988.

   !     INTEGER*6 IFLTAB(*), IADD

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 12) WRITE(MUnit, 99001) Ifltab(KUnit)
   99001 FORMAT(t8, "-----DSS---Debug:  Enter ZDELET;  Unit:", i4)

   !     Lock file for multiple User Access (unless call from rename)
   IF (IRenam == 0) CALL zmultu(Ifltab, .TRUE.)

   !     Fin the pahtname bin block location
   CALL zcheck(Ifltab, Cpath, Npath, nhead, ndata, Lfound)

   IF (Lfound) THEN

      !     Set the status flag in the pathname bin to delete
      IF (IRenam == 2) THEN
         IPnbin(JPnbin + KBstat) = 3
      ELSE
         IPnbin(JPnbin + KBstat) = 2
      END IF
      i = Ifltab(KBnsiz)
      CALL zptrec(Ifltab, IPnbin, i, IPbadd, .FALSE.)

      !     Get the record information area
      NPpwrd = (Npath - 1) / NCpw + 1
      NPmwrd = (Npath - 1) / NCmw + 1
      iadd = IPnbin(JPnbin + NPpwrd + KBainf)
      CALL zgtrec(Ifltab, INfo, NInfo + NPpwrd, iadd, .FALSE.)

      !     Double Check that this is the correct pathname
      IF (Npath/=INfo(KInpat)) GOTO 100
      CALL hol2ch(INfo(KIpath), ctpath, NPmwrd)
      IF (Cpath(1:Npath)/=ctpath(1:Npath)) GOTO 100

      !     Set record information block status flag
      IF (IRenam == 2) THEN
         INfo(KIstat) = 3
      ELSE
         INfo(KIstat) = 2
      END IF
      CALL zptrec(Ifltab, INfo, NInfo + NPpwrd, iadd, .FALSE.)

      !     Erase last pathname checked from IFLTAB
      Ifltab(KLpatl) = 1

      IF (IRenam <= 1) THEN
         !     Increment dead space (will not include unused node space)
         Ifltab(KNrecs) = Ifltab(KNrecs) - 1
         Ifltab(KDead) = Ifltab(KDead) + NInfo + NPpwrd + nhead + ndata
         IF (IRenam == 0) THEN
            iadd = 1
            CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, iadd, .FALSE.)

            !     Write informative message

            IF (MLevel >= 3) WRITE(MUnit, 99002) Ifltab(KUnit), Cpath(1:Npath)
            99002 FORMAT(1X, "-----DSS---ZDELETE Unit", i4, ":  ", a)

            !     IF WE DELETED THE LAST RECORD, PRINT A WARNING MESSAGE
            IF ((MLevel >= 2) .AND. (Ifltab(KNrecs) <= 0)) WRITE(MUnit, 99003) Ifltab(KUnit)
            99003 FORMAT(1X, "-----DSS---ZDELETE Unit", i4, ":  WARNING:", &
                  "  DSS File Now Empty.")

         END IF
      END IF

   ELSE

      !     That record was not found!
      IF (MLevel >= 2) WRITE(MUnit, 99004) Ifltab(KUnit), Cpath(1:Npath)
      99004 FORMAT(" -----DSS---ZDELETE; Record Not Found, Unit:", i4, /, " Pathname: ", a)

   END IF

   !     Release Multiple User Acess
   IF (IRenam == 0) CALL zmultu(Ifltab, .FALSE.)

   IF (MLevel >= 12) WRITE(MUnit, 99005)
   99005 FORMAT(t8, "-----DSS---Debug:  Exit  ZDELET")

   RETURN

   100 np = INfo(KInpat)
   CALL zerror(Ifltab, 11, "ZDELET", 0, iadd, Cpath, Npath, ctpath, np)

END SUBROUTINE zdelet
