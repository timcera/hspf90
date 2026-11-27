SUBROUTINE zcatdr(Cdref, Ndref)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cdref
   INTEGER, INTENT(OUT) :: Ndref
   !
   ! Local variable declarations
   !
   INTEGER :: i, iday, idum, ierr, ilast, imon, inc, itime, iyr, jdum, jtime
   INTEGER(KIND=INT32) :: ilarge, jul, juls
   INTEGER, EXTERNAL :: inctim, jliymd
   INTEGER(KIND=INT32), EXTERNAL :: intgr, iymdjl
   EXTERNAL chrlnb, curtim, juldat
   !
   ! End of declarations
   !

   !     Catalog Date Reference
   !     If the D (Date) part of a time-series pathname
   !     is a reference relative to the current date, expand
   !     it to reflect the proper date.
   !     i.e., if D=M-2M, and today is 18MAR88, reset the
   !     D part to D=01JAN1988.

   Ndref = 0
   CALL chrlnb(Cdref, ilast)
   IF (ilast <= 6) THEN

      !     Is the first character a valid reference? (Day/Month/Year)
      itime = index("DMY", Cdref(1:1))
      IF (Cdref(1:1) == "T") itime = 1
      IF (itime/=0) THEN

         !     Check that the second character is a plus or minus (+/-)
         IF (index("+-", Cdref(2:2))/=0) THEN

            !     Get the number of periods to increment
            i = ilast - 2
            IF (i >= 2) THEN
               inc = intgr(Cdref, 2, i, ierr)
               IF (ierr == 0) THEN

                  !     Get the the lenght of the increment (Day/Month/Year)
                  jtime = index("DMY", Cdref(ilast:ilast))
                  IF (jtime/=0) THEN

                     !     Get the current date
                     CALL curtim(jul, i)

                     !     Truncate the current date into the beginning of the month or yr
                     idum = jliymd(jul, iyr, imon, iday)
                     IF (itime >= 2) THEN
                        iday = 1
                        IF (itime == 3) imon = 1
                     END IF
                     jul = iymdjl(iyr, imon, iday)

                     !     Now increment this time by the specified increment
                     IF (jtime == 1) THEN
                        !     By Days
                        jul = jul + inc
                     ELSE IF (jtime == 2) THEN
                        !     By Months
                        juls = jul
                        ilarge = 30
                        idum = inctim(ilarge, 1, inc, juls, 1440, jul, jdum)
                     ELSE
                        !     By Years
                        iyr = iyr + inc
                        jul = iymdjl(iyr, imon, iday)
                     END IF

                     !     Convert our finished julian date back into a character date
                     CALL juldat(jul, 104, Cdref, Ndref)
                  END IF
               END IF
            END IF
         END IF
      END IF
   END IF

END SUBROUTINE zcatdr
