SUBROUTINE zopnca(Cdssfi, Icunit, Lgenca, Lopnca, Lcatca, Icdunt, Lgencd, Lopncd, Lcatcd, Nrecs)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cdssfi
   INTEGER, INTENT(IN) :: Icunit
   LOGICAL, INTENT(IN) :: Lgenca
   LOGICAL, INTENT(OUT) :: Lopnca
   LOGICAL, INTENT(OUT) :: Lcatca
   INTEGER, INTENT(IN) :: Icdunt
   LOGICAL, INTENT(IN) :: Lgencd
   LOGICAL, INTENT(OUT) :: Lopncd
   LOGICAL, INTENT(OUT) :: Lcatcd
   INTEGER(KIND=INT32), INTENT(INOUT) :: Nrecs
   !
   ! Local variable declarations
   !
   CHARACTER(66) :: catfil
   CHARACTER(2) :: cchar
   CHARACTER(11), SAVE :: ccond
   CHARACTER(60) :: cline
   INTEGER :: i, ier, ierr, ilast, iunit, j, k, m, n, ncond, ns
   INTEGER(KIND=INT32), EXTERNAL :: intgr
   LOGICAL :: lcatlg, lcreat, lexist, lgen, lopen, lscrat
   INTEGER(KIND=INT32) :: nrec
   EXTERNAL ccreat, chrlnb, upcase
   !
   ! End of declarations
   !

   !     Generates a Catalog file name (from a DSS file name),
   !     then opens the file.  The file is checked to see if
   !     it contains a Catalog.

   !     This routine is for use by those programs accessing
   !     the Catalog (see ZCATLG)

   !     The catalog file name is the name of the DSS file
   !     with a "C" added on at the end.  On the PC, the
   !     "C" replaces the last character.  E.g.,
   !       DSS: DATAB       Catalog: DATABC       (HARRIS)
   !       DSS: DATAB.DSS   Catalog: DATAB.DSC    (PC)

   !     If a vaild Catalog name cannot be formed, or NRECS
   !     is -2, a scratch file is used on
   !     Harris Computers.  [File W5]

   !     Written by Bill Charley at HEC, 1990.

   !ADD C.ZDSSMZ

   DATA ccond/" Condensed "/

   IF (MLevel >= 11) THEN
      WRITE(MUnit, 99001) Cdssfi, Icunit, Icdunt, Lgenca, Lgencd
      99001 FORMAT(t6, "-----DSS---Debug:  Enter ZOPNCA;  DSS File: ", a, /, t17, &
            "Catalog Unit:", &
            i4, &
            &" Condensed Unit:", i4, /, t17, "Gen Catalog :", l4, " Gen Condensed: ", l4)
   END IF

   IF (Lopnca) THEN
      CLOSE(UNIT = Icunit)
      lopen = .FALSE.
   END IF

   IF (Lopncd) THEN
      CLOSE(UNIT = Icdunt)
      Lopncd = .FALSE.
   END IF

   Lcatca = .FALSE.
   Lcatcd = .FALSE.
   ns = Nrecs
   Nrecs = -1
   cchar = "CD"
   !     CCHAR = 'cd'

   Loop_1_3: DO j = 1, 2

      catfil = Cdssfi
      lgen = .FALSE.
      lopen = .FALSE.
      lcatlg = .FALSE.

      IF (j == 1) THEN
         iunit = Icunit
         lcreat = Lgenca
         ncond = 1
      ELSE
         iunit = Icdunt
         lcreat = Lgencd
         ncond = 11
      END IF
      IF (iunit > 0) THEN

         !     IF (NS.EQ.-2) THEN
         !     LSCRAT = .TRUE.
         !     ELSE
         lscrat = .FALSE.
         CALL chrlnb(catfil, ilast)
         !     ILAST = ILAST + 1
         !     CATFIL(ILAST:ILAST) = CCHAR(J:J)
         i = index(catfil, ".")
         IF (i == 0) i = ilast + 1
         catfil(i:i + 3) = ".DS" // cchar(j:j)
         !     ILAST = ILAST + 1
         !     CATFIL(ILAST:ILAST) = CCHAR(J:J)
         !     I = INDEX ( CATFIL(1:ILAST), '*')
         !     M = ILAST - I
         !     IF (M.GE.9) LSCRAT = .TRUE.
         !     ENDIF

         !     IF ((LSCRAT).AND.(J.EQ.2)) GO TO 200

         !     If not scratch, see if the file exists
         IF (.NOT.lscrat) THEN
            CALL chrlnb(catfil, ilast)
            INQUIRE(FILE=catfil(1:ilast), EXIST=lexist)
            IF (MLevel >= 12) WRITE(MUnit, 99002) lexist, catfil(1:ilast)
            99002 FORMAT(t17, "File Exists: ", l1, "  Name: -", a, "-")

            !     If it exists, open it
            IF (lexist) THEN
               OPEN(UNIT = iunit, FILE=catfil(1:ilast), IOSTAT=ierr)
               !     OPEN ( UNIT=IUNIT, FILE=CATFIL(1:ILAST), IOSTAT=IERR,
               !    * SHARE='DENYNONE')
               IF (ierr/=0) THEN
                  IF (MLevel >= 1) WRITE(MUnit, 99003) catfil(1:ilast), ccond(1:ncond), ierr
                  99003 FORMAT(/, " **** ZOPNCA - ERROR:  Unable to Access the Catalog", &
                        " File ****", &
                        & /, " Catalog File: ", a, ",  Condensed Catalog: ", a, /, " Error: ", i6)
                  IF (.NOT.lcreat) THEN
                  END IF
                  GOTO 50
                  !     LSCRAT = .TRUE.
                  !     IF (J.EQ.2) GO TO 200
               ELSE
                  lopen = .TRUE.

                  !     Check to see if it is already cataloged
                  DO k = 1, 20
                     READ(iunit, 99004, END=50) cline
                     CALL upcase(cline)
                     i = index(cline, "HECDSS")
                     IF (i > 0) THEN
                        m = index(cline, "CATALOG")
                        IF (m > 0) THEN
                           !     LCATLG = .TRUE.

                           DO n = 1, 10
                              READ(iunit, 99004, END=50) cline
                              CALL upcase(cline)
                              !     Check version 6 style catalog
                              i = index(cline, "OF RECORDS:")
                              IF (i > 0) THEN
                                 m = i + 11
                                 nrec = intgr(cline, m, 7, ier)
                                 IF (ier/=0) CYCLE
                                 !     Look for a pathanme slash within the next few lines
                                 Loop_4_1: DO i = 1, 10
                                    READ(iunit, 99004, END=50) cline(1:30)
                                    CALL upcase(cline(1:30))
                                    IF (index(cline(1:30), "TAG") > 0) THEN
                                       lcatlg = .TRUE.
                                       EXIT Loop_4_1
                                    END IF
                                 END DO Loop_4_1
                                 GOTO 50
                              END IF
                              !     Check for version 4 style of catalog
                              i = index(cline, "OF RECORDS =")
                              IF (i > 0) THEN
                                 m = i + 12
                                 nrec = intgr(cline, m, 5, ier)
                                 IF (ier/=0) CYCLE
                                 Loop_4_2: DO i = 1, 10
                                    READ(iunit, 99004, END=50) cline
                                    IF (index(cline, "/") > 0) THEN
                                       lcatlg = .TRUE.
                                       EXIT Loop_4_2
                                    END IF
                                 END DO Loop_4_2
                                 GOTO 50
                              END IF
                           END DO

                        END IF
                     END IF
                  END DO
               END IF

            ELSE
               IF (.NOT.lcreat) GOTO 50
               !     CREATE THE CATALOG FILE
               IF (MLevel >= 2) WRITE(MUnit, 99005) ccond(1:ncond), catfil(1:ilast)
               99005 FORMAT(a, "Catalog File Does Not Exist: ", a)
               CALL ccreat(catfil(1:ilast), 0, 0, 0, ierr)
               IF (ierr == 0) THEN
                  !     CALL CRETYP ( CATFIL, '40000164, 0, JERR)
                  IF (MLevel >= 2) WRITE(MUnit, 99006) catfil(1:ilast)
                  99006 FORMAT(" Created Catalog File: ", a)
                  lgen = .TRUE.

                  !     OPEN THE FILE
                  OPEN(UNIT = iunit, FILE=catfil(1:ilast), IOSTAT=ierr)
                  !     OPEN ( UNIT=IUNIT, FILE=CATFIL(1:ILAST), IOSTAT=IERR,
                  !    * SHARE='DENYNONE')
                  IF (ierr/=0) THEN
                     IF (MLevel >= 1) WRITE(MUnit, 99007) catfil(1:ilast), ierr
                     lopen = .FALSE.
                     EXIT Loop_1_3
                  ELSE
                     lopen = .TRUE.
                  END IF
               ELSE
                  IF (MLevel >= 1) WRITE(MUnit, 99007) ccond(1:ncond), catfil(1:ilast), ierr
                  GOTO 50
                  !     LSCRAT = .TRUE.
               END IF
            END IF
         END IF

         !     IF (LSCRAT) THEN
         !     IF (.NOT.LCREAT) GO TO 800
         !     CATFIL = 'W5 '
         !     CALL CHRLNB (CATFIL, ILAST)
         !     OPEN ( UNIT=IUNIT, FILE=CATFIL, IOSTAT=IERR)

         IF (ierr/=0) THEN
            IF (MLevel >= 1) WRITE(MUnit, 99007) catfil, ierr
            EXIT Loop_1_3
         ELSE
            lopen = .TRUE.
         END IF
      END IF
      !     ENDIF

      50 IF (lopen) REWIND(UNIT=iunit)
      IF ((MLevel >= 3) .AND. (.NOT.lgen) .AND. lopen) THEN
         WRITE(MUnit, 99008) ccond(1:ncond), catfil(1:ilast)
         99008 FORMAT(a, "Catalog File: ", a)
      END IF

      IF (j == 1) THEN
         Lcatca = lcatlg
         Lopnca = lopen
         Nrecs = nrec
      ELSE
         Lcatcd = lcatlg
         Lopncd = lopen
      END IF

   END DO Loop_1_3

   IF (MLevel >= 11) WRITE(MUnit, 99009) Nrecs, Lopnca, Lcatca, Lopncd, Lcatcd
   99009 FORMAT(t6, "-----DSS---Debug:  Exit ZOPNCA;  NRECS:", i7, /, t11, &
         &"Catalog File Opened, Cataloged:      ", 2L4, /t11, &
         &"Condensed File Opened, Condensed Cat:", 2L4)
   99004 FORMAT(a)
   99007 FORMAT(" --Unable to Create", a, "Catalog File: ", a, i8)

END SUBROUTINE zopnca
