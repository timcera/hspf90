SUBROUTINE zrenam(Ifltab, Cpatho, Npatho, Cpathn, Npathn, Lfound)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssnz_state
   USE hec_zdsscz_state
   USE hec_zdssiz_state
   USE hec_zdsslz_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpatho
   INTEGER, INTENT(INOUT) :: Npatho
   CHARACTER(*) :: Cpathn
   INTEGER, INTENT(INOUT) :: Npathn
   LOGICAL, INTENT(OUT) :: Lfound
   !
   ! Local variable declarations
   !
   INTEGER :: i, isize, j, jdata, jhead, nchead, ndata, nihead, nlen, nuhead
   INTEGER(KIND=INT32), DIMENSION(50) :: inforn
   EXTERNAL holchr, zcheck, zdelet, zmultu, znwrit, zptrec
   !
   ! End of declarations
   !

   !     This subroutine renames record in a DSS file by flagging the
   !     infromation block of the old name with a rename delete flag,
   !     then writing a new information block (and pathname bin) with
   !     the new pathname, but pointing to the existing data and header
   !     areas.  This subroutine works in conjunction with ZDELET and
   !     ZWRITE.

   !     IRENAM is flag indicating rename status:
   !        0:  No rename
   !        1:  Deleting old record for rename
   !        2:  Renaming this record

   !     Written by Bill Charley at HEC, 1988.

   !     INTEGER*6 IFLTAB(*), INFORN(50)
   !     INTEGER IFLTAB(*), INFORN(50)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSCZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit)
   99001 FORMAT(t6, "-----DSS---Debug:  Enter ZRENAM;  Unit:", i4)

   !     Make sure the guy is not trying to rename the pathname to itself
   IF (Npathn == Npatho) THEN
      IF (Cpathn(1:Npathn) == Cpatho(1:Npatho)) THEN

         !     The new pathname is the same as the old!
         IF (MLevel >= 2) WRITE(MUnit, 99002) Ifltab(KUnit), Cpatho(1:Npatho)
         99002 FORMAT(" -----DSS---ZRENAM:  New Pathname Same as Old;", "  Unit:", i4, /, &
               & " Pathname: ", a)
         Lfound = .FALSE.
         GOTO 100
      END IF
   END IF

   !     Get multiple user access
   CALL zmultu(Ifltab, .TRUE.)

   IRenam = 2

   !     Set a delete flag for the old pathname, and at the
   !     same time get information from the INFO block
   CALL zdelet(Ifltab, Cpatho, Npatho, Lfound)
   IF (.NOT.Lfound) THEN

      !     The original (old) record was not found!
      IF (MLevel >= 2) WRITE(MUnit, 99003) Ifltab(KUnit), Cpatho(1:Npatho)
      99003 FORMAT(" -----DSS---ZRENAM:  Cannot Find Record Specified;", "  Unit:", i4, /, &
            &" Pathname: ", a)
      Lfound = .FALSE.
   ELSE

      nlen = KIres - KIpass + 1
      DO i = 1, nlen
         j = i + NPpwrd + KIpass - 1
         inforn(i) = INfo(j)
      END DO

      IRntyp = INfo(NPpwrd + KItype)
      ndata = INfo(NPpwrd + KIndat)
      nihead = INfo(NPpwrd + KInihe)
      nchead = INfo(NPpwrd + KInche)
      nuhead = INfo(NPpwrd + KInuhe)
      CALL holchr(INfo(NPpwrd + KItag), 1, NTagc, CRntag, 1)

      !     Make sure that the new pathname does not already exist
      LWrite = .TRUE.
      CALL zcheck(Ifltab, Cpathn, Npathn, jhead, jdata, Lfound)
      !     If the new record already exists, delete it.
      IF (Lfound) THEN
         IRenam = 1
         CALL zdelet(Ifltab, Cpathn, Npathn, Lfound)
         IRenam = 2
      END IF

      CALL znwrit(Ifltab, Cpathn, Npathn, nihead, nchead, nuhead, ndata)

      !     Store the information block

      NPpwrd = (Npathn - 1) / NCpw + 1
      DO i = 1, nlen
         j = i + NPpwrd + KIpass - 1
         INfo(j) = inforn(i)
      END DO

      isize = NPpwrd + NInfo
      CALL zptrec(Ifltab, INfo, isize, IPnbin(JPnbin + NPpwrd + KBainf), .FALSE.)

      Lfound = .TRUE.
      LWrite = .FALSE.

      IF (MLevel >= 3) WRITE(MUnit, 99004) Ifltab(KUnit), Cpatho(1:Npatho), Cpathn(1:Npathn)
      99004 FORMAT(" -----DSS---ZRENAM;  Unit", i4, ";", /, " Old Pathname: ", a, /, " New" // &
            " Pathname: ", &
            & a)
   END IF

   100 IRenam = 0
   !     Release multiple user access
   CALL zmultu(Ifltab, .FALSE.)
   IF (MLevel >= 11) WRITE(MUnit, 99005)
   99005 FORMAT(t6, "-----DSS---Debug:  Exit  ZRENAM")
   RETURN

END SUBROUTINE zrenam
