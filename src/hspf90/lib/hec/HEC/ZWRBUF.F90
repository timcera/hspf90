SUBROUTINE zwrbuf(Ifltab, Cpath, Ihead, Nhead, Nthead, Idata, Ndata, Ntdata, Lend)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssiz_state
   USE hec_zdssnz_state
   USE hec_zdsslz_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), INTENT(IN) :: Cpath
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ihead
   INTEGER, INTENT(IN) :: Nhead
   INTEGER, INTENT(IN) :: Nthead
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Idata
   INTEGER, INTENT(IN) :: Ndata
   INTEGER, INTENT(IN) :: Ntdata
   LOGICAL, INTENT(IN) :: Lend
   !
   ! Local variable declarations
   !
   CHARACTER(90) :: ctpath
   INTEGER :: i, istat, jdata, jhead, nd, ndstor, nh, nhstor, npath
   LOGICAL :: ldone, lfound, lnew
   INTEGER(KIND=INT32) :: nadd
   EXTERNAL ch2hol, chrlnb, hol2ch, zabort, zcheck, zmultu, znwrit, zowrit, zptrec, zrdinf
   !
   ! End of declarations
   !

   !     Bufferd write to the DSS file

   !     Written by Bill Charley at HEC, 1989.

   !     INTEGER*6 IFLTAB(*), IDATA(*), IHEAD(*), NADD

   !     INTEGER IFLTAB(*), IDATA(*), IHEAD(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSLZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifltab(KUnit), Cpath, Nhead, Nthead, Ndata, Ntdata, Lend
   99001 FORMAT(t6, "-----DSS---Debug: Enter ZWRBUF", /, t10, "UNIT =", i4, "  PATH: ", a, /, t10, &
         &"NHEAD:", i7, ";  NTHEAD:", i7, /, t10, "NDATA:", i7, ";  NTDATA:", i7, /, t10, &
         &"LEND: ", l1)

   CALL chrlnb(Cpath, npath)
   NPpwrd = (npath - 1) / NCpw + 1
   NPmwrd = (npath - 1) / NCmw + 1

   !     IF (IFLTAB(1).NE.6) THEN
   !     CALL ZWRIT4 ( IFLTAB, CPATH, NPATH, IHEAD, NHEAD,
   !    * IDATA, NDATA, IPLAN, LFOUND)
   !     RETURN
   !     ENDIF

   !     Is this the first call for this record?
   LWrite = .TRUE.
   lnew = .TRUE.
   IF (Ifltab(KWbnpa) == npath) THEN
      CALL hol2ch(Ifltab(KWbpat), ctpath, NPmwrd)
      IF (Cpath(1:npath) == ctpath(1:npath)) lnew = .FALSE.
   END IF

   IF (lnew) THEN

      !     Initialize the number of header and data stored to zero
      nhstor = 0
      ndstor = 0

      !     Set Multiple User Access and read the permanent section
      CALL zmultu(Ifltab, .TRUE.)

      !     Check if record exists
      IF (MLevel >= 14) WRITE(MUnit, *) "-ZWRITE:  Check PATH"
      CALL zcheck(Ifltab, Cpath, npath, jhead, jdata, lfound)
      LBwrit = .TRUE.

      !     If the pathname was not found by ZCHECK write new pointers

      IF (.NOT.lfound) THEN

         IF (Ntdata < 0) THEN
            nd = Ndata
         ELSE
            nd = Ntdata
         END IF

         CALL znwrit(Ifltab, Cpath, npath, 0, 0, Nthead, nd)

      ELSE

         IF (LProtc) GOTO 300
         !     If we are re-writing an old record, and the size is
         !     unknown, we must write it at the end of the file.
         !     Set the size a little larger than the current to force this
         IF (Ntdata < 0) THEN
            CALL zrdinf(Ifltab, Cpath, nh, nd, istat)
            jhead = INfo(NPpwrd + KInuhe) + INfo(NPpwrd + KInche) + INfo(NPpwrd + KInuhe)
            nd = nd + jhead + 2
         ELSE
            nd = Ntdata
         END IF

         CALL zowrit(Ifltab, Cpath, npath, 0, 0, Nthead, nd)

         IF (Ntdata < 0) THEN
            Ifltab(KFsize) = Ifltab(KFsize) - jhead - jdata + Nthead
            IPnbin(JPnbin + NPpwrd + KBndat) = Ndata
            INfo(NPpwrd + KIndat) = Ndata
         END IF

      END IF

      IF (Ntdata < 0) THEN
         Ifltab(KWbsiz) = 2
      ELSE
         Ifltab(KWbsiz) = 1
      END IF
      Ifltab(KWbnpa) = npath
      Ifltab(KWbhad) = INfo(NPpwrd + KIauhe)
      Ifltab(KWbdad) = INfo(NPpwrd + KIadat)
      CALL ch2hol(Cpath, Ifltab(KWbpat), NPmwrd)

   END IF

   !     Now store header and data arrays
   IF (Nhead > 0) THEN
      NSize = Nhead + Ifltab(KWbhad) - INfo(NPpwrd + KIauhe)
      !     Is this header size greater than that allocated?
      IF (NSize > INfo(NPpwrd + KInuhe)) THEN

         WRITE(MUnit, 99002) Cpath(1:npath), INfo(NPpwrd + KInuhe), NSize
         99002 FORMAT(/, " -----DSS***  ZWRBUF;  Error:  Insufficient Header", &
               & " Space Allocated -----", /, &
               &" The total amount of header space allocated is less than", /, &
               &" the amount attempting to store", /, " Pathname: ", a, /, " Allocated Size:", &
               & i8, ";  Current Size:", i8, /)
         CALL zabort(Ifltab, 320, "ZWRBUF", 0, nadd, " ")
         GOTO 200
      ELSE
         CALL zptrec(Ifltab, Ihead, Nhead, Ifltab(KWbhad), .FALSE.)
         Ifltab(KWbhad) = Ifltab(KWbhad) + Nhead
      END IF
   END IF

   IF (Ndata > 0) THEN
      NSize = Ndata + Ifltab(KWbdad) - INfo(NPpwrd + KIadat)
      !     Is this data size greater than that allocated?
      IF (Ifltab(KWbsiz)/=1) THEN
         IPnbin(JPnbin + NPpwrd + KBndat) = NSize
         IPnbin(JPnbin + NPpwrd + KBlnda) = NSize
         INfo(NPpwrd + KIndat) = NSize
         INfo(NPpwrd + KIlnda) = NSize
         Ifltab(KFsize) = Ifltab(KFsize) + Ndata
      ELSE IF (NSize > INfo(NPpwrd + KIndat)) THEN
         GOTO 200
      END IF
      CALL zptrec(Ifltab, Idata, Ndata, Ifltab(KWbdad), .FALSE.)
      Ifltab(KWbdad) = Ifltab(KWbdad) + Ndata
   END IF

   !     Are we done yet?
   IF (Ntdata < 0) THEN
      ldone = Lend
   ELSE
      nhstor = nhstor + Nhead
      ndstor = ndstor + Ndata
      IF ((nhstor >= Nthead) .AND. (ndstor >= Ntdata)) THEN
         ldone = .TRUE.
      ELSE
         ldone = .FALSE.
      END IF
   END IF

   IF (ldone) THEN
      i = Ifltab(KBnsiz)
      CALL zptrec(Ifltab, IPnbin, i, IPbadd, .FALSE.)
      NSize = NPpwrd + NInfo
      CALL zptrec(Ifltab, INfo, NSize, IPnbin(JPnbin + NPpwrd + KBainf), .FALSE.)
      nadd = 1
      CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .FALSE.)
      Ifltab(KWbnpa) = 0

      !     Dump the buffers and unlock the file
      CALL zmultu(Ifltab, .FALSE.)
      LBwrit = .FALSE.
      LWrite = .FALSE.

      IF (MLevel >= 3) THEN
         IF (L80col) THEN
            WRITE(MUnit, 99003) Cpath(1:npath)
            99003 FORMAT(" --ZWRITE: ", a)
         ELSE
            WRITE(MUnit, 99004) Ifltab(KUnit), INfo(NPpwrd + KIver), Cpath(1:npath)
            99004 FORMAT(" -----DSS---ZWRITE Unit", i4, "; Vers.", i5, ":", 2X, a)
         END IF
      END IF

   END IF

   100 IF (MLevel >= 11) WRITE(MUnit, 99005)
   99005 FORMAT(t6, "-----DSS---Debug: Exit ZWRBUF")
   LProtc = .FALSE.
   RETURN

   200 WRITE(MUnit, 99006) Cpath(1:npath), INfo(NPpwrd + KIndat), NSize
   99006 FORMAT(/, " -----DSS***  ZWRBUF;  Error:  Insufficient Data", " Space Allocated -----", /,&
         &" The total amount of data space allocated is less than", /, &
         &" the amount attempting to store", /, " Pathname: ", a, /, " Allocated Size:", i8, &
         &";  Current Size:", i8, /)
   CALL zabort(Ifltab, 330, "ZWRBUF", 0, nadd, " ")

   300 IF (MLevel >= 2) WRITE(MUnit, 99007) Cpath(1:npath)
   99007 FORMAT(" -----DSS---ZWRITE;  Record Already Exists", /, &
         &" IPLAN set to write for new records only (no data written)", /, " Pathname: ", a)
   GOTO 100

END SUBROUTINE zwrbuf
