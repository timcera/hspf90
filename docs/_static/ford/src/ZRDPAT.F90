SUBROUTINE zrdpat(Iunit, Ipos, Inumb, Ctag, Cpath, Npath, Lend)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdss_catalog_state, ONLY: CPdate, &
         CPprog
   USE hec_zdssmz_state, ONLY: munit
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iunit
   INTEGER(KIND=INT32), INTENT(INOUT) :: Ipos
   INTEGER(KIND=INT32), INTENT(OUT) :: Inumb
   CHARACTER(*), INTENT(OUT) :: Ctag
   CHARACTER(*) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   LOGICAL, INTENT(OUT) :: Lend
   !
   ! Local variable declarations
   !
   CHARACTER(40), SAVE :: cformt
   CHARACTER(140) :: cline
   INTEGER :: i, iploc, jerr, nlen
   LOGICAL, SAVE :: ltag
   EXTERNAL chrlnb
   !
   ! End of declarations
   !

   !    Read Pathnames according to reference numbers from the catalog file

   !     Written by Bill Charley at HEC, 1990.

   !ADD C.ZDSSMZ

   Lend = .FALSE.
   nlen = len(Cpath)
   IF (nlen > 80) THEN
      Cpath = " "
      nlen = 80
   END IF

   IF (Ipos == 0) THEN
      REWIND Iunit
      !     Begin reading through file, looking for a pathname
      DO i = 1, 20
         READ(Iunit, 99001, END=500) cline
         99001 FORMAT(a)
         !     Does this line contain a pathname ?
         iploc = index(cline, "  /")

         IF (iploc > 0) THEN
            !     Yes - Make a format to read it and other pathnames in the file
            iploc = iploc + 2
            IF (cline(6:6) == " ") THEN
               ltag = .FALSE.
               CPdate = " "
               CPprog = " "
               WRITE(cformt, 99002) iploc
               99002 FORMAT("(I5,T", i2.2, ",A)")
            ELSE
               ltag = .TRUE.
               WRITE(cformt, 99003) iploc
               99003 FORMAT("(I6,2X,A8,2X,A6,2X,A7,T", i2.2, ",A)")
            END IF

            !     Now read the reference number, tag, and pathname
            IF (ltag) THEN
               READ(cline, cformt, ERR=600, IOSTAT=jerr) Ipos, Ctag, CPprog, CPdate, &
                     Cpath(1:nlen)
            ELSE
               READ(cline, cformt, ERR=600, IOSTAT=jerr) Ipos, Cpath(1:nlen)
               Ctag = " "
            END IF
            IF (Ipos >= Inumb) GOTO 200
            GOTO 100
         END IF

      END DO
      GOTO 500
   END IF
   100 Loop_1_1: DO

      IF (ltag) THEN
         READ(Iunit, cformt, END=400, ERR=600, IOSTAT=jerr) Ipos, Ctag, CPprog, CPdate, &
               Cpath(1:nlen)
      ELSE
         READ(Iunit, cformt, END=400, ERR=600, IOSTAT=jerr) Ipos, Cpath(1:nlen)
         Ctag = " "
      END IF
      IF (Ipos >= Inumb) EXIT Loop_1_1
   END DO Loop_1_1

   200 Inumb = Ipos
   CALL chrlnb(Cpath(1:nlen), Npath)

   300 RETURN

   !     We have reached the end of the catalog,
   !     Set IPOS as a flag, and save the number of the last pathname
   400 Inumb = Ipos
   Lend = .TRUE.
   GOTO 300

   500 WRITE(MUnit, 99004)
   99004 FORMAT(/" -----DSS--- ZRDPAT:  Error - Unable to Recognize", " the Catalog File ", /)
   GOTO 400

   600 WRITE(MUnit, 99005) jerr, cformt
   99005 FORMAT(/" -----DSS--- ZRDPAT:  Error during Read from", " the Catalog File ", / &
         " Error:", &
         i5, ",  Format: ", a, /)
   GOTO 400

END SUBROUTINE zrdpat
