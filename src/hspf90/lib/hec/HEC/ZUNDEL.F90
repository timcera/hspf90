SUBROUTINE zundel(Ifltab, Cpath, Npath, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssnz_state
   USE hec_zdssiz_state
   USE hec_zdsslz_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: ctpath
   INTEGER :: i, ndata, nhead, np
   INTEGER(KIND=INT32) :: iadd
   LOGICAL :: lfound
   EXTERNAL hol2ch, zcheck, zerror, zgtrec, zmultu, zptrec, zudall
   !
   ! End of declarations
   !

   !     Undeletes records in a DSS previously deleted by ZDELET.
   !     ZDELET sets a flag in the pathname bin and data area
   !     indicating that the record has been deleted.  The
   !     data is not really deleted until a squeez by DSSUTL.

   !     Written by Bill Charley at HEC, 1988.

   !     INTEGER*6 IFLTAB(*), IADD

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 12) WRITE(MUnit, 99001)
   99001 FORMAT(t8, "-----DSS---Debug: Enter ZUNDEL")

   !     IF (IFLTAB(1).NE.6) THEN
   !     WRITE (MUNIT, *)'ZUNDEL:  DSS file is not version 6!'
   !     WRITE (MUNIT, *)'Can only undelete with version 6 files'
   !     RETURN
   !     ENDIF

   Istat = 0
   LUndel = .TRUE.

   !     Should all records in the file be undeleted??
   IF (Cpath(1:Npath) == "ALL") THEN
      CALL zudall(Ifltab, 0)
   ELSE

      !     Just undelete a single  record

      !     Lock file for multiple User Access
      CALL zmultu(Ifltab, .TRUE.)

      !     Find the pathname bin block location
      Ifltab(KLpatl) = -1
      CALL zcheck(Ifltab, Cpath, Npath, nhead, ndata, lfound)

      IF (lfound) THEN

         !     Make sure the status flag is set to delete
         IF (IPnbin(JPnbin + KBstat)/=2) THEN
            IF (MLevel >= 2) WRITE(MUnit, 99002) Ifltab(KUnit), Cpath(1:Npath)
            99002 FORMAT(" -----DSS***ZUNDEL Unit", i4, ":  Record Already Exists;", / &
                  " Pathname: " &
                  , a)
            Istat = 2
            GOTO 100
         END IF

         !     Reset the status flag in the pathname bin to OK
         IPnbin(JPnbin + KBstat) = 1
         i = Ifltab(KBnsiz)
         CALL zptrec(Ifltab, IPnbin, i, IPbadd, .FALSE.)

         !     Get the record information area
         NPpwrd = (Npath - 1) / NCpw + 1
         NPmwrd = (Npath - 1) / NCmw + 1
         iadd = IPnbin(JPnbin + NPpwrd + KBainf)
         CALL zgtrec(Ifltab, INfo, NInfo + NPpwrd, iadd, .FALSE.)

         !     Double Check that this is the correct pathname
         IF (Npath/=INfo(KInpat)) GOTO 200
         CALL hol2ch(INfo(KIpath), ctpath, NPmwrd)
         IF (Cpath(1:Npath)/=ctpath(1:Npath)) GOTO 200

         !     Reset record information block status flag
         INfo(KIstat) = 1
         CALL zptrec(Ifltab, INfo, NInfo + NPpwrd, iadd, .FALSE.)

         !     Decrement dead space
         Ifltab(KNrecs) = Ifltab(KNrecs) + 1
         Ifltab(KDead) = Ifltab(KDead) - (NInfo + NPpwrd + nhead + ndata)
         iadd = 1
         CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, iadd, .FALSE.)

         !     Write informative message

         IF (MLevel >= 3) WRITE(MUnit, 99003) Ifltab(KUnit), Cpath(1:Npath)
         99003 FORMAT(1X, "-----DSS---ZUNDEL Unit", i4, ":  ", a)

      ELSE

         !     That record was not found!
         IF (MLevel >= 2) WRITE(MUnit, 99004) Ifltab(KUnit), Cpath(1:Npath)
         99004 FORMAT(" -----DSS***ZUNDEL Unit", i4, ":  Unable to Find Record;", / &
               " Pathname: ", a)
         Istat = 1

      END IF

   END IF

   !     Release Multiple User Acess
   100 CALL zmultu(Ifltab, .FALSE.)
   LUndel = .FALSE.

   IF (MLevel >= 12) WRITE(MUnit, 99005)
   99005 FORMAT(t8, "-----DSS---Debug:  Exit ZUNDEL")

   RETURN

   200 np = INfo(KInpat)
   CALL zerror(Ifltab, 11, "ZUNDEL", np, iadd, Cpath, Npath, ctpath, np)

END SUBROUTINE zundel
