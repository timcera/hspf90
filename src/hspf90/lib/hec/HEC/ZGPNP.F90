SUBROUTINE zgpnp(Cline, Ca, Cb, Cc, Cd, Ce, Cf, Nparts)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cline
   CHARACTER(*), INTENT(OUT) :: Ca
   CHARACTER(*), INTENT(OUT) :: Cb
   CHARACTER(*), INTENT(OUT) :: Cc
   CHARACTER(*), INTENT(OUT) :: Cd
   CHARACTER(*), INTENT(OUT) :: Ce
   CHARACTER(*), INTENT(OUT) :: Cf
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Nparts
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(12) :: clettr
   CHARACTER(32) :: cpart
   INTEGER :: i, nfield, nlen
   INTEGER, DIMENSION(12) :: ibf, ief, ilf
   INTEGER, DIMENSION(6) :: ist
   LOGICAL :: lset
   EXTERNAL chrlnb, parseq
   !
   ! End of declarations
   !

   !     Searches character string CLINE for pathname parts
   !     The parts are specified by their part letter (A, B, C, D, E,
   !     or F), followed by an equal sign then the corresponding part.
   !     Information other than the parts may be in CLINE, as long as
   !     it can be distinguished from the parts.
   !     A typlical line might be:
   !        ZR=IN  A=ALLEGHENY, B=SOUTH FORK F=,

   !     Written by Bill Charley at HEC, September 1989

   DO i = 1, 6
      ist(i) = Nparts(i)
      Nparts(i) = -1
   END DO

   CALL parseq(Cline, 12, nfield, clettr, ibf, ief, ilf)

   IF (nfield == 0) THEN
      Nparts(1) = -10
      RETURN
   END IF

   lset = .FALSE.
   DO i = 1, nfield

      IF (ilf(i) > 0) THEN
         cpart = Cline(ibf(i):ief(i))
         CALL chrlnb(cpart, nlen)
      ELSE
         cpart = " "
         nlen = 0
      END IF

      IF (clettr(i) == "A") THEN
         IF (ist(1)/=-2) THEN
            Ca = cpart
            Nparts(1) = nlen
            lset = .TRUE.
         END IF

      ELSE IF (clettr(i) == "B") THEN
         IF (ist(2)/=-2) THEN
            Cb = cpart
            Nparts(2) = nlen
            lset = .TRUE.
         END IF

      ELSE IF (clettr(i) == "C") THEN
         IF (ist(3)/=-2) THEN
            Cc = cpart
            Nparts(3) = nlen
            lset = .TRUE.
         END IF

      ELSE IF (clettr(i) == "D") THEN
         IF (ist(4)/=-2) THEN
            Cd = cpart
            Nparts(4) = nlen
            lset = .TRUE.
         END IF

      ELSE IF (clettr(i) == "E") THEN
         IF (ist(5)/=-2) THEN
            Ce = cpart
            Nparts(5) = nlen
            lset = .TRUE.
         END IF

      ELSE IF (clettr(i) == "F") THEN
         IF (ist(6)/=-2) THEN
            Cf = cpart
            Nparts(6) = nlen
            lset = .TRUE.
         END IF

      END IF

   END DO
   IF (.NOT.lset) Nparts(1) = -10

END SUBROUTINE zgpnp
