SUBROUTINE zopcat(Cdssfi, Catfil, Icunit, Lopen, Lcatlg, Lcreat, Nrec)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cdssfi
   CHARACTER(*), INTENT(INOUT) :: Catfil
   INTEGER, INTENT(OUT) :: Icunit
   LOGICAL, INTENT(OUT) :: Lopen
   LOGICAL, INTENT(OUT) :: Lcatlg
   LOGICAL, INTENT(INOUT) :: Lcreat
   INTEGER(KIND=INT32), INTENT(OUT) :: Nrec
   !
   ! Local variable declarations
   !
   CHARACTER(60) :: cline
   INTEGER :: i, ier, ierr, ilast, j, k, n, ncf, ndf
   INTEGER(KIND=INT32), EXTERNAL :: intgr
   LOGICAL :: lexist, lscrat

   EXTERNAL upcase, chrlnb, ccreat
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
   !       DSS: datab.dss   Catalog: datab.dssc   (Unix)

   !     If a vaild Catalog name cannot be formed, or the first two
   !     characters of CATFIL are '.T', a scratch file is used on
   !     Harris Computers.  [File W5]

   !     Written by Bill Charley at HEC, 1983.

   !ADD C.ZDSSMZ

   Nrec = -1
   Lcatlg = .FALSE.
   ndf = len(Cdssfi)
   IF (ndf > 66) ndf = 66
   ncf = len(Catfil)
   IF (ncf > 66) ncf = 66

   IF (Lopen) THEN
      CLOSE(UNIT = Icunit)
      Lopen = .FALSE.
   END IF

   !     IF (CATFIL(1:2).EQ.'.T') THEN
   !     LSCRAT = .TRUE.
   !     ELSE
   lscrat = .FALSE.
   Catfil = Cdssfi
   CALL chrlnb(Catfil, ilast)
   i = index(Catfil, ".")
   IF (i == 0) i = ilast + 1
   !     IF (ILAST.LT.NCF) THEN
   !     ILAST = ILAST + 1
   !     CATFIL(ILAST:ILAST) = 'C'
   !     I = INDEX ( CATFIL(1:ILAST), '*')
   !     J = ILAST - I
   !     IF (J.GE.9) LSCRAT = .TRUE.
   !     ELSE
   !     LSCRAT = .TRUE.
   !     ENDIF
   IF (i + 3 <= ncf) Catfil(i:i + 3) = ".DSC"
   !     ILAST = ILAST + 1
   !     CATFIL(ILAST:ILAST) = 'c'

   !     If not scratch, see if the file exists
   IF (.NOT.lscrat) THEN
      CALL chrlnb(Catfil, ilast)
      INQUIRE(FILE=Catfil(1:ilast), EXIST=lexist)

      !     If it exists, open it
      IF (lexist) THEN
         OPEN(UNIT = Icunit, FILE=Catfil(1:ilast), IOSTAT=ierr)
         IF (ierr/=0) THEN
            IF (MLevel >= 1) WRITE(MUnit, 99001) Catfil(1:ilast), ierr
            IF (.NOT.Lcreat) THEN
            END IF
            RETURN
            !     LSCRAT = .TRUE.
         ELSE
            Lopen = .TRUE.

            !     Check to see if it is already cataloged
            loop80: DO k = 1, 20
               READ(Icunit, 99002, END=99999) cline
               CALL upcase(cline)
               i = index(cline, "HECDSS")
               IF (i > 0) THEN
                  j = index(cline, "CATALOG")
                  IF (j > 0) THEN
                     !     LCATLG = .TRUE.

                     DO n = 1, 10
                        READ(Icunit, 99002, END=99999) cline
                        CALL upcase(cline)
                        !     Check version 6 style catalog
                        i = index(cline, "OF RECORDS:")
                        IF (i > 0) THEN
                           j = i + 11
                           Nrec = intgr(cline, j, 7, ier)
                           IF (ier/=0) CYCLE
                           !     Look for a pathanme slash within the next few lines
                           Loop_3_1: DO i = 1, 10
                              READ(Icunit, 99002, END=100) cline
                              IF (index(cline, "/") > 0) THEN
                                 Lcatlg = .TRUE.
                                 EXIT Loop_3_1
                              END IF
                           END DO Loop_3_1
                           GOTO 100
                        END IF
                        !     Check for version 4 style of catalog
                        i = index(cline, "OF RECORDS =")
                        IF (i > 0) THEN
                           j = i + 12
                           Nrec = intgr(cline, j, 5, ier)
                           IF (ier/=0) CYCLE
                           Loop_3_2: DO i = 1, 10
                              READ(Icunit, 99002, END=100) cline
                              IF (index(cline, "/") > 0) THEN
                                 Lcatlg = .TRUE.
                                 EXIT Loop_3_2
                              END IF
                           END DO Loop_3_2
                           GOTO 100
                        END IF
                     END DO

                  END IF
               END IF
            END DO loop80
         END IF

      ELSE
         !     CREATE THE CATALOG FILE
         IF (MLevel >= 2) WRITE(MUnit, 99003) Catfil(1:ilast)
         99003 FORMAT(" Catalog File Does Not Exist: ", a)
         IF (.NOT.Lcreat) RETURN
         CALL ccreat(Catfil(1:ilast), 0, 0, 0, ierr)
         IF (ierr == 0) THEN
            !     CALL CRETYP ( CATFIL, '40000164, 0, JERR)
            IF (MLevel >= 2) WRITE(MUnit, 99004) Catfil(1:ilast)
            99004 FORMAT(" Created Catalog File: ", a)

            !     OPEN THE FILE
            OPEN(UNIT = Icunit, FILE=Catfil(1:ilast), IOSTAT=ierr)
            IF (ierr/=0) THEN
               IF (MLevel >= 1) WRITE(MUnit, 99001) Catfil(1:ilast), ierr
               Lopen = .FALSE.
               RETURN
            ELSE
               Lopen = .TRUE.
            END IF
         ELSE
            IF (MLevel >= 1) WRITE(MUnit, 99005) Catfil(1:ilast), ierr
            99005 FORMAT(" --Unable to Create Catalog File: ", a, i8)
            RETURN
            !     LSCRAT = .TRUE.
         END IF
      END IF
   END IF

   !     IF (LSCRAT) THEN
   !     IF (.NOT.LCREAT) RETURN
   !     CATFIL = 'W5 '
   !     CALL CHRLNB (CATFIL, ILAST)
   !     OPEN ( UNIT=ICUNIT, FILE=CATFIL, IOSTAT=IERR)

   IF (ierr/=0) THEN
      IF (MLevel >= 1) WRITE(MUnit, 99001) Catfil, ierr
      RETURN
   ELSE
      Lopen = .TRUE.
   END IF
   !     ENDIF

   100 REWIND Icunit
   IF (MLevel >= 3) WRITE(MUnit, 99006) Catfil(1:ilast)
   99006 FORMAT(" Catalog File: ", a)
   99001 FORMAT(/, " **** ZOPCAT - ERROR:  Unable to Access the Catalog", " File ****", /, &
         &" Catalog File: ", a)
   99002 FORMAT(a)

   99999 END SUBROUTINE zopcat
