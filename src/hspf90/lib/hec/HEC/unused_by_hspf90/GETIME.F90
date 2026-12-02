SUBROUTINE getime(Cin, Ibline, Lenlin, Juls, Istime, Jule, Ietime, Istat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXF = 10
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cin
   INTEGER, INTENT(INOUT) :: Ibline
   INTEGER, INTENT(IN) :: Lenlin
   INTEGER(KIND=INT32), INTENT(INOUT) :: Juls
   INTEGER, INTENT(OUT) :: Istime
   INTEGER(KIND=INT32), INTENT(OUT) :: Jule
   INTEGER, INTENT(OUT) :: Ietime
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: cline
   CHARACTER(3), DIMENSION(12), SAVE :: cmon
   CHARACTER(16) :: ctmp, cvar
   INTEGER :: i, idum, ierr, ierror, ilast, itime, j, n, nfield, nper, nvar
   INTEGER, DIMENSION(10) :: ibf, ief, ilf
   INTEGER, EXTERNAL :: ihm2m, inctim, intgr, nscan
   INTEGER(KIND=INT32), DIMENSION(4), SAVE :: intl
   INTEGER(KIND=INT32) :: jul
   LOGICAL :: lcur, ledate, lendfl, lsdate, lstart, lstime
   EXTERNAL chrlnb, curtim, datjul, parsli, upcase
   !
   ! End of declarations
   !

   !     GETS STARTING AND ENDING DATES AND TIMES FROM A TIME
   !     COMMAND LINE

   !     ISTAT =  0      NO ERROR
   !     ISTAT = -1      ERROR OCCURED

   !     INTEGER INTL(4)

   DATA cmon/"JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC"/
   DATA intl/525600, 42300, 1440, 60/

   Istat = 0

   IF (Lenlin/=0) THEN
      cline = Cin(Ibline:Ibline + Lenlin - 1)
      CALL upcase(cline)

      IF (Istime == -1) Istime = 1
      IF (Ietime == -1) Ietime = 1440

      !     SEPERATE LINE INTO FIELDS
      CALL parsli(cline, MAXF, nfield, ibf, ief, ilf)
      IF (nfield/=0) THEN
         Loop_1_1: DO

            !     INITIALIZE LOCAL VARIABLES
            lsdate = .FALSE.
            lstime = .FALSE.
            ledate = .FALSE.
            lcur = .FALSE.
            lendfl = .FALSE.

            DO n = 1, nfield

               !     MOVE THIS FIELD INTO IVAR
               IF (ilf(n) == 0) CYCLE
               IF (ilf(n) > 16) EXIT Loop_1_1
               cvar = cline(ibf(n):ief(n))

               IF ((n == 1) .OR. ((n == 2) .AND. (nfield > 2))) THEN
                  lstart = .TRUE.
               ELSE
                  lstart = .FALSE.
               END IF

               !     Is this a reference to the current time, or another time (e.g. E)
               IF (index("DTBSE", cvar(1:1)) > 0) THEN
                  !     LOOK FOR A CURRENT DATE AND TIME FLAG (I.E. "T")
                  IF (cvar(1:1) == "T") THEN
                     lcur = .TRUE.
                     !     STARTING DATE AND TIME, OR ENDING?
                     IF (n == 1) THEN
                        CALL curtim(Juls, Istime)
                        lsdate = .TRUE.
                        lstime = .TRUE.
                     ELSE
                        CALL curtim(Jule, Ietime)
                        ledate = .TRUE.
                     END IF

                     !     ELSE CHECK DATE FLAG ("D")
                  ELSE IF (cvar(1:1) == "D") THEN
                     lcur = .TRUE.
                     !     BEGINNING DATE, OR ENDING DATE?
                     IF (.NOT.lsdate) THEN
                        CALL curtim(Juls, idum)
                        lsdate = .TRUE.
                     ELSE
                        CALL curtim(Jule, idum)
                        ledate = .TRUE.
                     END IF

                     !     Is this an ending date with a reference to the starting date
                     !     (e.g., "S+5H")
                  ELSE IF ((cvar(1:1) == "B") .OR. (cvar(1:1) == "S")) THEN
                     Jule = Juls
                     Ietime = Istime
                     ledate = .TRUE.
                     lstart = .FALSE.

                     !     Is this a starting date with a reference to the ending date
                     !     (e.g., "E-1M")
                  ELSE IF (cvar(1:1) == "E") THEN
                     !     This reference must always be in the first field
                     IF (n > 1) EXIT Loop_1_1
                     !     Since we may not know the ending date, compute the
                     !     ending date first, then come back ad compute this
                     !     (fool the code by setting the numb of fields to 1
                     !     after computing the ending date)
                     IF (nfield == 1) THEN
                        IF (Jule <= 0) EXIT Loop_1_1
                        Juls = Jule
                        Istime = Ietime
                        lsdate = .TRUE.
                        lstime = .TRUE.
                     ELSE
                        lendfl = .TRUE.
                        CYCLE
                     END IF
                  END IF

                  !     Remove "T" (or D, S, etc.)
                  ctmp = cvar(2:)
                  cvar = ctmp
                  CALL chrlnb(cvar, ilast)
                  IF (ilast == 0) CYCLE
               END IF

               !     SCAN FOR A DATE VALUE (IE. A MONTH)
               DO i = 1, 12
                  j = index(cvar, cmon(i))
                  IF (j > 0) GOTO 5
               END DO
               j = index(cvar, "/")

               5 IF (j/=0) THEN
                  !     IT IS A DATE
                  CALL datjul(cvar, jul, ierror)
                  IF (ierror == -1) EXIT Loop_1_1
                  !     BEGINNING DATE OR ENDING DATE?
                  IF (.NOT.lsdate) THEN
                     Juls = jul
                     lsdate = .TRUE.
                  ELSE IF (.NOT.ledate) THEN
                     Jule = jul
                     ledate = .TRUE.
                  ELSE
                     EXIT Loop_1_1
                  END IF
                  CYCLE
               END IF

               !     NO DATE FOUND
               !     EITHER A TIME, OR A TIME OFFSET (EG. T-36H)
               !     SCAN FOR A TIME VALUE
               j = nscan(cvar, 1, 5, "1234567890 ", 1, 11)
               IF (j/=0) THEN

                  !     MUST BE A TIME OFFSET (EG. -36H)
                  CALL chrlnb(cvar, nvar)
                  j = index("YMDH", cvar(nvar:nvar))
                  IF (j == 0) EXIT Loop_1_1
                  nper = intgr(cvar, 1, nvar - 1, ierr)
                  IF (ierr/=0) EXIT Loop_1_1

                  IF (lstart) THEN
                     j = inctim(intl(j), 0, nper, Juls, Istime, Juls, Istime)
                  ELSE
                     j = inctim(intl(j), 0, nper, Jule, Ietime, Jule, Ietime)
                  END IF
               ELSE

                  !     A TIME VALUE (EG. 0900)
                  itime = ihm2m(cvar)
                  IF (itime < 0) EXIT Loop_1_1
                  !     BEGINNING OR ENDING TIME?
                  IF (.NOT.lstime) THEN
                     Istime = itime
                     lstime = .TRUE.
                  ELSE IF ((n == 2) .AND. (lcur)) THEN
                     Istime = itime
                     lstime = .TRUE.
                  ELSE
                     Ietime = itime

                  END IF
               END IF

            END DO

            IF (lendfl) THEN
               nfield = 1
               CYCLE
            END IF

            RETURN
         END DO Loop_1_1
      END IF
   END IF

   Istat = -1
   Juls = -777777
   Jule = -777777
   Istime = -1
   Ietime = -1

END SUBROUTINE getime
