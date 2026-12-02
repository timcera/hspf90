SUBROUTINE zrdcat(Iunit, Lall, Junit, Ctags, Ntags, Cpath, Npath, Nfound)
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iunit
   LOGICAL, INTENT(INOUT) :: Lall
   INTEGER, INTENT(INOUT) :: Junit
   CHARACTER(*), INTENT(INOUT), DIMENSION(*) :: Ctags
   INTEGER, INTENT(IN) :: Ntags
   CHARACTER(*), DIMENSION(*) :: Cpath
   INTEGER, INTENT(OUT), DIMENSION(*) :: Npath
   INTEGER, INTENT(OUT) :: Nfound
   !
   ! Local variable declarations
   !
   CHARACTER(16) :: cformt
   CHARACTER(140) :: cline
   CHARACTER(80) :: cp
   CHARACTER(8) :: ct
   INTEGER :: i, iploc, jerr
   LOGICAL, SAVE :: lfirst
   EXTERNAL chrlnb
   !
   ! End of declarations
   !

   !     Read Pathnames from the catalog file
   !     Use the tag to search for the pathname or read all pathnames
   !     (if LALL is true).
   !     If JUNIT is greater than zero, write to that units instead or
   !     returning paths to the calling program.
   !     ZTAGPA is an alternative routine (and may be prefered!)

   !     Written by Bill Charley at HEC, 1990.

   !ADD C.ZDSSMZ

   DATA lfirst/.TRUE./

   Nfound = 0
   IF ((lfirst) .OR. (.NOT.Lall) .OR. (Npath(1) <= 0)) THEN

      IF (Lall) THEN
         lfirst = .FALSE.
      ELSE
         DO i = 1, Ntags
            Npath(i) = 0
         END DO
      END IF

      REWIND Iunit
      !     If we are writing pathname out to a file, clear that file
      IF (Junit > 0) THEN
         REWIND Junit
         WRITE(Junit, *, ERR=700, IOSTAT=jerr) " "
         REWIND Junit
      END IF

      !     Begin reading through file, looking for a pathname
      DO i = 1, 20
         READ(Iunit, 99001, END=500) cline
         99001 FORMAT(a)
         !     Does this line contain a pathname ?
         iploc = index(cline(1:60), "  /")
         IF (iploc > 0) THEN
            !     Yes - Make a format to read it and other pathnames in the file
            iploc = iploc + 2
            WRITE(cformt, 99002) iploc
            99002 FORMAT("(8X,A8,T", i2.2, "A)")
            !     Now read the tag, and pathname
            READ(cline, cformt, ERR=600, END=400, IOSTAT=jerr) ct, cp
            GOTO 200
         END IF
      END DO
      GOTO 500

   END IF

   100 READ(Iunit, cformt, END=400, ERR=600, IOSTAT=jerr) ct, cp

   200 IF (Lall) THEN
      Cpath(1) = cp
      CALL chrlnb(Cpath(1), Npath(1))
      Ctags(1) = ct
      Nfound = 1
      GOTO 300
   END IF

   Loop_1_1: DO i = 1, Ntags
      IF (Npath(i) == 0) THEN
         IF (ct == Ctags(i)) THEN
            Nfound = Nfound + 1
            IF (Junit > 0) THEN
               WRITE(Junit, 99003) Nfound, ct, cp
               99003 FORMAT(i6, 2X, a, 4X, a)
               Npath(i) = 80
            ELSE
               Cpath(i) = cp
               CALL chrlnb(cp, Npath(i))
            END IF
            IF (Nfound < Ntags) EXIT Loop_1_1
            GOTO 300
         END IF
      END IF
   END DO Loop_1_1
   GOTO 100

   300 RETURN

   !     Reached end of catalog file.
   400 IF (Lall) lfirst = .TRUE.
   GOTO 300

   500 IF (MLevel >= 1) WRITE(MUnit, 99004)
   99004 FORMAT(/" -----DSS--- ZRDCAT:  Error - Unable to Recognize", " the Catalog File ", /)
   GOTO 300

   600 IF (MLevel >= 1) WRITE(MUnit, 99005) jerr
   99005 FORMAT(/" -----DSS--- ZRDCAT:  Error during Read from", " the Catalog File ", / &
         " Error:", &
         & i5, /)
   GOTO 300

   700 IF (MLevel >= 1) WRITE(MUnit, 99006) Junit, jerr
   99006 FORMAT(/" -----DSS--- ZRDCAT:  Error during Write, Unit:", i4, /, " Error:", i5, /)
   GOTO 300

END SUBROUTINE zrdcat
