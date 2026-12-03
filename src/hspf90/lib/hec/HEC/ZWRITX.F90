SUBROUTINE zwritx(Ifltab, Cpath, Npath, Iihead, Nihead, Ichead, Nchead, Iuhead, Nuhead, Idata, &
      Ndata, Jtype, Iplan, Istat, Lfound)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kunit, &
         kfsize, &
         kreado, &
         kiadat, &
         kiver, &
         kiaihe, &
         kiache, &
         kiauhe
   USE hec_zdsslz_state, ONLY: lwrite, &
         lprotc
   USE hec_zdssiz_state, ONLY: info, &
         nppwrd, &
         itype
   USE hec_zdssmz_state, ONLY: l80col, &
         munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(IN) :: Cpath
   INTEGER, INTENT(INOUT) :: Npath
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iihead
   INTEGER, INTENT(INOUT) :: Nihead
   INTEGER(KIND=INT32), INTENT(INOUT) :: Ichead
   INTEGER, INTENT(INOUT) :: Nchead
   INTEGER(KIND=INT32), INTENT(INOUT) :: Iuhead
   INTEGER, INTENT(INOUT) :: Nuhead
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Idata
   INTEGER, INTENT(INOUT) :: Ndata
   INTEGER, INTENT(IN) :: Jtype
   INTEGER, INTENT(INOUT) :: Iplan
   INTEGER, INTENT(OUT) :: Istat
   LOGICAL, INTENT(INOUT) :: Lfound
   !
   ! Local variable declarations
   !
   INTEGER :: i, jdata, jhead, nd, nh, nuh
   EXTERNAL zcheck, zgtrec, zmultu, znwrit, zowrit, zptrec, zrdinf
   !
   ! End of declarations
   !

   !     Main routine for writing data to DSS file
   !     Written by Bill Charley, HEC, May 1988

   !     IPLAN = 0   Always write
   !     IPLAN = 1   Only write if new record
   !     IPLAN = 2   Only write if old record

   !ADD C.ZDSSKZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)
   !     INTEGER*6 IIHEAD(*), ICHEAD, IUHEAD, IDATA(*)

   !     INTEGER IIHEAD(*), IDATA(*)

   Istat = 0

   IF (MLevel >= 12) WRITE(MUnit, 99001) Ifltab(KUnit), Nihead, Nchead, Nuhead, Ndata, Jtype, &
         Iplan, Ifltab(KFsize), Cpath(1:Npath)
   99001 FORMAT(/, t8, "-----DSS---Debug: Enter ZWRITX,  Unit:", i4, /, t12, "NIHEAD:", i5, &
         "  NCHEAD:", i5, "  NUHEAD:", i5, /, t12, "NDATA:", i6, "  TYPE:", i4, "  PLAN =", &
         i3, "  File Size:", i9, /, t12, "Pathname: ", a)

   !     Check for garbage write
   IF ((Npath <= 3) .OR. (Npath > 80)) GOTO 300
   IF (ichar(Cpath(1:1)) < 47) GOTO 300
   IF (Ndata <= 0) THEN

      IF (MLevel >= 1) WRITE(MUnit, 99002) Ndata, Cpath
      99002 FORMAT(" -----DSS---ZWRITE:  ERROR;  Invalid Number of Data:", i8, /, " Pathname: ", a)
      Istat = -11
   ELSE

      !     If we are writing over an existing record, and NUHEAD is less
      !     than zero, keep the existing user header.  IUHEAD must be
      !     dimensioned to at least ABS(NUHEAD)
      nuh = abs(Nuhead)

      !     IF (IFLTAB(1).NE.6) THEN
      !     CALL ZWRIT4 ( IFLTAB, CPATH, NPATH, IUHEAD, NUH,
      !    * IDATA, NDATA, IPLAN, LFOUND)
      !     RETURN
      !     ENDIF

      !     Are we in a read only state?
      IF (Ifltab(KReado) == 1) THEN

         IF (MLevel >= 1) WRITE(MUnit, 99003) Cpath
         99003 FORMAT(" -----DSS---ZWRITE:  ERROR;  File has Read Access Only", /, &
               " Pathname: ", a)
         Istat = -12
      ELSE

         !     Set Multiple User Access, and read the permanent
         !     section of the file
         LWrite = .TRUE.
         CALL zmultu(Ifltab, .TRUE.)

         !     Check if record exists
         IF (MLevel >= 14) WRITE(MUnit, *) "-ZWRITX:  Check PATH"
         CALL zcheck(Ifltab, Cpath, Npath, jhead, jdata, Lfound)

         !     CHECK FOR IPLAN CODES

         IF (Iplan == 1) THEN
            IF (Lfound) GOTO 200
         ELSE IF (Iplan == 2) THEN
            IF (.NOT.Lfound) THEN

               IF (MLevel >= 2) WRITE(MUnit, 99004) Cpath(1:Npath)
               99004 FORMAT(" -----DSS---ZWRITE;  Record Does Not Exist", /, " IPLAN", &
                     " set to write for existing records only (no data written)", /, &
                     " Pathname: ", a)
               Istat = -1
               GOTO 100
            END IF
         END IF

         IType = Jtype

         !     If the pathname was not found by ZCHECK write new pointers

         IF (.NOT.Lfound) THEN

            CALL znwrit(Ifltab, Cpath, Npath, Nihead, Nchead, nuh, Ndata)

         ELSE

            !  **** RE-WRITE OLD RECORD ****
            IF (LProtc) GOTO 200

            IF ((Nuhead < 0) .AND. (jhead > 0)) THEN
               nuh = min0(nuh, jhead)
               CALL zrdinf(Ifltab, Cpath, nh, nd, i)
               CALL zgtrec(Ifltab, [Iuhead], nuh, INfo(NPpwrd + KIauhe), .FALSE.)
            END IF

            CALL zowrit(Ifltab, Cpath, Npath, Nihead, Nchead, nuh, Ndata)

         END IF

         !     The Pathname Bin and Information Blocks have been updated
         !     Store the header and data arrays

         !     Store the header array
         IF (MLevel >= 14) WRITE(MUnit, *) "-ZWRITX:  Store header arrays"
         IF (Nihead > 0) CALL zptrec(Ifltab, Iihead, Nihead, INfo(NPpwrd + KIaihe), .FALSE.)
         IF (Nchead > 0) CALL zptrec(Ifltab, [Ichead], Nchead, INfo(NPpwrd + KIache), .FALSE.)
         IF (nuh > 0) CALL zptrec(Ifltab, [Iuhead], nuh, INfo(NPpwrd + KIauhe), .FALSE.)

         !     Store the data array
         IF (MLevel >= 14) WRITE(MUnit, *) "-ZWRITX:  Store data"
         CALL zptrec(Ifltab, Idata, Ndata, INfo(NPpwrd + KIadat), .FALSE.)

         IF (MLevel >= 3) THEN
            IF (L80col) THEN
               WRITE(MUnit, 99005) Cpath(1:Npath)
               99005 FORMAT(" --ZWRITE: ", a)
            ELSE
               WRITE(MUnit, 99006) Ifltab(KUnit), INfo(NPpwrd + KIver), Cpath(1:Npath)
               99006 FORMAT(" -----DSS---ZWRITE Unit", i4, "; Vers.", i5, ":", 2X, a)
            END IF
         END IF
      END IF
   END IF

   !     Make sure that all information has been physically written
   !     to the disk (request a buffer dump), and
   !     Release the file for multiple user access
   100 CALL zmultu(Ifltab, .FALSE.)

   IF (MLevel >= 12) WRITE(MUnit, 99007) Lfound, Ifltab(KFsize)
   99007 FORMAT(t8, "-----DSS---Debug: EXIT ZWRITX", /, t12, "FOUND ", l1, "  FILE SIZE =", i9)
   LWrite = .FALSE.
   LProtc = .FALSE.

   RETURN

   200 IF (MLevel >= 2) WRITE(MUnit, 99008) Cpath(1:Npath)
   99008 FORMAT(" -----DSS---ZWRITE;  Record Already Exists", /, &
         " IPLAN set to write for new records only (no data written)", /, " Pathname: ", a)
   Istat = -2
   GOTO 100

   300 IF (MLevel >= 1) WRITE(MUnit, 99009) Cpath
   99009 FORMAT(" -----DSS---ZWRITE:  ERROR;  Invalid Pathname", /, " Pathname: ", a)
   Istat = -10
   GOTO 100

END SUBROUTINE zwritx
