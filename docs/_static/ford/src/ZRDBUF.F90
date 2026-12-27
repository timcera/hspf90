SUBROUTINE zrdbuf(Ifltab, Cpath, Ihbuff, Khbuff, Nhbuff, Idbuff, Kdbuff, Ndbuff, Lend, Iplan, &
      Lfound)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: &
         kunit, &
         kinpat, &
         kipath, &
         kiadat, &
         kiver, &
         kiauhe, &
         krbnpa, &
         krbhbe, &
         krbhen, &
         krbdbe, &
         krbden, &
         krbpat
   USE hec_zdssiz_state, ONLY: info, &
         nppwrd, &
         npmwrd
   USE hec_zdssnz_state, ONLY: ncmw, &
         ncpw
   USE hec_zdsslz_state, ONLY: lread
   USE hec_zdssmz_state, ONLY: l80col, &
         munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ihbuff
   INTEGER, INTENT(IN) :: Khbuff
   INTEGER, INTENT(OUT) :: Nhbuff
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Idbuff
   INTEGER, INTENT(IN) :: Kdbuff
   INTEGER, INTENT(OUT) :: Ndbuff
   LOGICAL, INTENT(OUT) :: Lend
   INTEGER, INTENT(INOUT) :: Iplan
   LOGICAL, INTENT(OUT) :: Lfound
   !
   ! Local variable declarations
   !
   CHARACTER(90) :: ctpath
   INTEGER :: istat, jdata, jhead, npath
   LOGICAL :: lnew
   INTEGER(KIND=INT32) :: nadd
   EXTERNAL ch2hol, chrlnb, hol2ch, zgtrec, zrdinf
   !
   ! End of declarations
   !

   !     Bufferd read from the DSS file
   !     Main subroutine for reading data from the DSS file

   !     Written by Bill Charley at HEC, 1989.

   !     INTEGER*6 IFLTAB(*), IDBUFF(*), IHBUFF(*), NADD
   !     INTEGER IFLTAB(*), IDBUFF(*), IHBUFF(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit), Cpath
   99001 FORMAT(t6, "-----DSS---Debug: Enter ZRDBUF", /, t10, "UNIT =", i4, "  PATH: ", a)

   CALL chrlnb(Cpath, npath)
   NPpwrd = (npath - 1) / NCpw + 1
   NPmwrd = (npath - 1) / NCmw + 1

   !     IF (IFLTAB(1).NE.6) THEN
   !     NHBUFF = KHBUFF
   !     NDBUFF = KDBUFF
   !     LEND = .TRUE.
   !     CALL ZREAD4 ( IFLTAB, CPATH, NPATH, IHBUFF, NHBUFF,
   !    * IDBUFF, NDBUFF, IPLAN, LFOUND)
   !     RETURN
   !     ENDIF

   !     Is this the first call for this record?
   lnew = .TRUE.
   LRead = .TRUE.
   IF (Ifltab(KRbnpa) == npath) THEN
      CALL hol2ch(Ifltab(KRbpat), ctpath, NPmwrd)
      IF (Cpath(1:npath) == ctpath(1:npath)) THEN
         IF (npath == INfo(KInpat)) THEN
            CALL hol2ch(INfo(KIpath), ctpath, NPmwrd)
            IF (Cpath(1:npath) == ctpath(1:npath)) lnew = .FALSE.
         END IF
      END IF
   END IF

   IF (lnew) THEN

      IF (MLevel >= 10) WRITE(MUnit, *) "--ZRDBUF:  New Record"

      !     Yes.  Read the information block

      CALL zrdinf(Ifltab, Cpath, jhead, jdata, istat)
      Ndbuff = jdata
      Nhbuff = jhead
      IF (istat == 0) THEN
         Lfound = .TRUE.
      ELSE
         Lfound = .FALSE.
      END IF

      !     If the record does not exist, write message then return
      IF (.NOT.Lfound) THEN
         Nhbuff = 0
         Ndbuff = 0
         IF ((Iplan/=2) .OR. (MLevel > 4)) THEN
            IF (MLevel >= 2) WRITE(MUnit, 99002) Ifltab(KUnit), Cpath(1:npath)
            99002 FORMAT(" -----DSS--- ZREAD:  Cannot Find Record Specified;", "  Unit:", i3, /, &
                  " Pathname: ", a)
         END IF
         GOTO 100
      END IF

      !     Don't attempt to read more than what is stored
      IF (Kdbuff < Ndbuff) Ndbuff = Kdbuff
      IF (Khbuff < Nhbuff) Nhbuff = Khbuff

      Ifltab(KRbnpa) = npath
      CALL ch2hol(Cpath, Ifltab(KRbpat), NPmwrd)

      !     Read the Header array
      nadd = INfo(NPpwrd + KIauhe)
      IF (Nhbuff > 0) CALL zgtrec(Ifltab, Ihbuff, Nhbuff, nadd, .FALSE.)

      Ifltab(KRbhbe) = nadd + Nhbuff
      Ifltab(KRbhen) = nadd + jhead - 1

      !     Read the data array
      nadd = INfo(NPpwrd + KIadat)
      IF (Ndbuff > 0) CALL zgtrec(Ifltab, Idbuff, Ndbuff, nadd, .FALSE.)

      Ifltab(KRbdbe) = nadd + Ndbuff
      Ifltab(KRbden) = nadd + jdata - 1

      !     Write the message that the data was read
      IF (((MLevel >= 4) .AND. (Iplan/=2)) .OR. (MLevel > 5)) THEN
         IF (L80col) THEN
            WRITE(MUnit, 99003) Cpath(1:npath)
            99003 FORMAT(" --ZREAD:  ", a)
         ELSE
            WRITE(MUnit, 99004) Ifltab(KUnit), INfo(NPpwrd + KIver), Cpath(1:npath)
            99004 FORMAT(" -----DSS--- ZREAD Unit", i4, "; Vers.", i5, ":", 2X, a)
         END IF
      END IF

   ELSE

      IF (MLevel >= 10) WRITE(MUnit, *) "--ZRDBUF:  Second Read"

      !     Read the header block
      Nhbuff = Ifltab(KRbhen) - Ifltab(KRbhbe) + 1
      IF (Nhbuff > 0) THEN
         nadd = Ifltab(KRbhbe)
         IF (Khbuff < Nhbuff) Nhbuff = Khbuff
         CALL zgtrec(Ifltab, Ihbuff, Nhbuff, nadd, .FALSE.)
         Ifltab(KRbhbe) = nadd + Nhbuff
      END IF

      !     Read the data block
      Ndbuff = Ifltab(KRbden) - Ifltab(KRbdbe) + 1
      IF (Ndbuff > 0) THEN
         nadd = Ifltab(KRbdbe)
         IF (Kdbuff < Ndbuff) Ndbuff = Kdbuff
         CALL zgtrec(Ifltab, Idbuff, Ndbuff, nadd, .FALSE.)
         Ifltab(KRbdbe) = nadd + Ndbuff
      END IF

      Lfound = .TRUE.

   END IF

   !     Has all the data been read?
   IF ((Ifltab(KRbdbe) > Ifltab(KRbden)) .AND. (Ifltab(KRbhbe) > Ifltab(KRbhen))) THEN
      Lend = .TRUE.
      Ifltab(KRbnpa) = 0
   ELSE
      Lend = .FALSE.
   END IF

   100 LRead = .FALSE.
   IF (MLevel >= 11) WRITE(MUnit, 99005) Lfound
   99005 FORMAT(t6, "-----DSS--Debug: EXIT ZRDBUF", /, t14, "FOUND = ", l1)

END SUBROUTINE zrdbuf
