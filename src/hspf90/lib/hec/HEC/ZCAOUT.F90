SUBROUTINE zcaout(Ifltab, Icunit, Icdunt, Lcdcat, Norecs)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssca_state, ONLY: lextnd, &
         iorder, &
         isunit, &
         maxprt, &
         mtotal, &
         int32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   USE hec_zdsscm_state, ONLY: lmap, &
         lccdat, &
         mapunt
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(INOUT) :: Icunit
   INTEGER, INTENT(INOUT) :: Icdunt
   LOGICAL, INTENT(INOUT) :: Lcdcat
   INTEGER(KIND=INT32), INTENT(IN) :: Norecs
   !
   ! Local variable declarations
   !
   CHARACTER(32), SAVE :: cdash
   CHARACTER(10) :: cformt
   CHARACTER(140) :: cline, clinel, cstr
   CHARACTER(52), DIMENSION(6) :: cpart
   CHARACTER(80) :: cpath
   CHARACTER(8) :: ctag
   INTEGER :: i, ibegin, iblock, iday, idum1, idum2, iend, iendl, ierr, iloop, imon, ist, istat, &
         iyr, j, mpart, n, nstr, nvals
   INTEGER, DIMENSION(6) :: ibpart, iepart, ilpart, ilprtl
   INTEGER(KIND=INT32) :: intl, inumb, julel, juls, julsl
   LOGICAL, DIMENSION(6) :: lblank
   LOGICAL :: lmiss, lwrite
   EXTERNAL chrlnb, datjul, zbegdt, zgintl, zincbk, zirbeg, zupath
   !
   ! End of declarations
   !

   !     Write out the sorted file to the catalog file, and the condensed
   !     catalog file, if set.

   !     Written by Troy Nicolini at HEC, 1989.

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSCA

   !ADD C.ZDSSMZ

   !ADD C.ZDSSCM

   DATA cdash/"- - - - - - - - - - - - - - - - "/

   IF (MLevel >= 11) WRITE(MUnit, 99001)
   99001 FORMAT(t6, "-----DSS---Debug:  Enter ZCAOUT")

   !     Initializations.
   DO i = 1, 6
      ilprtl(i) = 1
      cpart(i) = " "
   END DO
   lwrite = .FALSE.
   lmiss = .FALSE.
   juls = -2
   julsl = -3
   julel = -4
   cstr = " "

   MTotal = MTotal + 1
   WRITE(cformt, 99002) MTotal
   99002 FORMAT("(T", i3.3, ",I6)")
   !60   FORMAT ('(T',I3.3,',A )')
   REWIND(ISunit(2))

   !     Read each record from the sorted file
   DO iloop = 1, Norecs

      !     Read the record number of the sorted file
      READ(ISunit(2), cformt, END=100) inumb
      !     Read the catalog line corresponging to that number
      READ(ISunit(3), REC=inumb) cstr(1:128)

      !     Read the sorted catalog
      !     READ (ISUNIT(2), CFORMT, END=800) CSTR

      IF (.NOT.LExtnd) THEN

         !     Short version of catalog
         CALL chrlnb(cstr(1:90), nstr)
         WRITE(Icunit, 99003, ERR=200) iloop, cstr(1:nstr)
         IF (LMap) WRITE(MApunt, 99004, ERR=200) cstr(9:nstr)

      ELSE

         !     Extended Version of Catalog
         CALL chrlnb(cstr, nstr)
         WRITE(Icunit, 99003, ERR=200) iloop, cstr(1:nstr)
         IF (LMap) WRITE(MApunt, 99004, ERR=200) cstr(49:nstr)
      END IF

      !     Is a compressed catalog being produced?
      IF (.NOT.Lcdcat) CYCLE

      DO n = 1, 6
         lblank(n) = .TRUE.
      END DO

      cline = " "
      ctag = cstr(1:8)

      IF (.NOT.LExtnd) THEN
         cpath = cstr(11:)
      ELSE
         cpath = cstr(49:)
      END IF

      !     Insert the tag at the start of the line.
      iend = MAxprt(7)
      cline(1:iend) = ctag

      CALL zupath(cpath, ibpart, iepart, ilpart, istat)

      DO n = 1, 5
         mpart = IOrder(n)

         ibegin = iend + 3
         iend = ibegin + MAxprt(mpart) - 1

         !     Test for missing part.
         IF (ilpart(mpart) == 0) THEN
            cline(ibegin:ibegin + 5) = "(null)"

            !     Test for equality of parts.
         ELSE IF ((cpath(ibpart(mpart):iepart(mpart)) == cpart(mpart)(1:ilprtl(mpart))) .AND. &
                  (lblank(mpart))) THEN
            cline(ibegin:iend - 1) = cdash

            !     Otherwise write part to CLINE and update the lagging variables.
         ELSE
            cline(ibegin:iend) = cpath(ibpart(mpart):iepart(mpart))
            ilprtl(mpart) = ilpart(mpart)
            cpart(mpart) = cpath(ibpart(mpart):iepart(mpart))
            j = IOrder(n + 1)
            lblank(j) = .FALSE.
         END IF

      END DO

      !     Set up to test whether the date part of the current line is
      !     in sequence with date part of the lagging line. This is only
      !     necessary if parts ABCFE  of the current line are the same as
      !     parts ABCFE  of the lagging line.  (I.e. LBLANK  is true.)

      IF (lblank(4)) THEN
         IF ((ilpart(4) < 7) .OR. (ilpart(5) < 4)) THEN
            juls = -10
            GOTO 50
         END IF

         !     Get the julian date of this pathname
         CALL datjul(cpath(ibpart(4):iepart(4)), juls, ierr)
         IF (ierr == 0) THEN
            julel = julsl
            ist = 1

            !     Get the julian date for the next block
            CALL zgintl(intl, cpath(ibpart(5):iepart(5)), nvals, ist)
            IF (ist == 0) THEN
               !     Regular interval
               CALL zbegdt(julel, intl, iyr, imon, iday, iblock)
            ELSE IF (ist == 1) THEN
               !     Irregular interval
               CALL zirbeg(Ifltab, julel, cpath(ibpart(5):iepart(5)), iyr, imon, iday, iblock, &
                     idum1, idum2)
            ELSE
               !     Not time series
               julel = -5
               GOTO 50
            END IF
            !     Increment the date to the next block
            CALL zincbk(iblock, julel, iyr, imon, iday)
         END IF
      END IF

      !     End of date set up block.

      50 ibegin = iend + 3
      iend = ibegin + MAxprt(4) - 1

      !     Test for missing part.
      IF (ilpart(4) == 0) THEN
         cline(ibegin:ibegin + 5) = "(null)"
         lwrite = .TRUE.

         !     Test for equality of previous parts and whether dates are in
         !     sequence.  Hyphenate current date onto lagging line.
         !     Update lagging variable JULSL.
      ELSE IF (lblank(4) .AND. (juls == julel)) THEN
         clinel(iendl + 1:iendl + 3) = " - "
         clinel(iendl + 4:iendl + 4 + MAxprt(4)) = cpath(ibpart(4):iepart(4))
         CALL datjul(cpath(ibpart(4):iepart(4)), julsl, ierr)

      ELSE IF (lblank(4) .AND. (juls/=julel) .AND. (LCcdat)) THEN
         clinel(iendl + 1:iendl + 3) = " - "
         clinel(iendl + 4:iendl + 6 + MAxprt(4)) = cpath(ibpart(4):iepart(4)) // " *"
         lmiss = .TRUE.
         CALL datjul(cpath(ibpart(4):iepart(4)), julsl, ierr)

         !     Otherwise, write the current date to CLINE and
         !     update the lagging variables.
      ELSE
         cline(ibegin:iend) = cpath(ibpart(4):iepart(4))
         CALL datjul(cpath(ibpart(4):iepart(4)), julsl, ierr)
         ilprtl(4) = ilpart(4)
         cpart(4) = cpath(ibpart(4):iepart(4))
         lwrite = .TRUE.
      END IF

      IF (lwrite) THEN
         IF (iloop > 1) WRITE(Icdunt, 99005, ERR=200) clinel
         clinel = cline
         iendl = ibegin + ilpart(4) - 1
         lwrite = .FALSE.
      END IF

   END DO

   IF (Lcdcat) THEN
      IF (lwrite) THEN
         WRITE(Icdunt, 99005, ERR=200) cline
      ELSE
         WRITE(Icdunt, 99005, ERR=200) clinel
      END IF
      IF (lmiss) WRITE(Icdunt, 99006, ERR=200)
      99006 FORMAT("   *  Record time span has missing periods.")
   END IF

   100 LCcdat = .FALSE.

   IF (MLevel >= 11) WRITE(MUnit, 99007)
   99007 FORMAT(t6, "-----DSS---Debug:  EXIT ZCAOUT")
   RETURN

   !     Error during write.
   200 WRITE(MUnit, 99008)
   99008 FORMAT(/" **** ERROR - ZCAT:   Error during write to", " the catalog file ****", /, &
         " Unable to complete catalog ")
   GOTO 100
   99003 FORMAT(i6, 2X, a)
   99004 FORMAT(a)
   99005 FORMAT(1X, a)

END SUBROUTINE zcaout
