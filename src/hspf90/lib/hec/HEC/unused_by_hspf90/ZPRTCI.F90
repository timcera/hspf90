SUBROUTINE zprtci(Ifltab, Lall, Cparts)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state
   USE hec_zdssts_state
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   LOGICAL, INTENT(INOUT) :: Lall
   CHARACTER(*), DIMENSION(*) :: Cparts
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: cline
   REAL :: d
   INTEGER :: i, imeth, jline, jnext, jsize, n, next
   LOGICAL :: l
   EXTERNAL chrlnb, zgetci, zgtrec, zprtc
   !
   ! End of declarations
   !

   !     Print Data Compression Infromation to unit MUNIT

   !     Written by Bill Charley at HEC, 1989

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   !ADD C.ZDSSTS

   !ADD C.ZDSSMZ

   IF (Ifltab(KCompn) == 0) THEN

      WRITE(MUnit, 99001)
      99001 FORMAT(/, " No Default Compression Methods have been", " set for this DSS file.", /)

   ELSE

      jsize = Ifltab(KCompn)
      CALL zgtrec(Ifltab, ilbuff(1), jsize, Ifltab(KCompi), .FALSE.)

      jnext = 1

      !     Loop through each set, comparing pathname parts
      !     LOOP
      !     IF (JNEXT.GT.IFLTAB(KCOMPN)) EXIT LOOP
      Loop_1_1: DO WHILE ((jnext <= Ifltab(KCompn)) .AND. (jnext > 0))

         IF (Lall) THEN
            next = jnext
            IF (ilbuff(next) <= 0) EXIT Loop_1_1
         ELSE
            next = -99
            CALL zgetci(Ifltab, Cparts, imeth, d, l, l, next)
            IF (imeth <= 0) THEN

               !     No compression method found for this set of pathname parts
               jline = 1
               cline = " "
               DO i = 1, 6
                  CALL chrlnb(Cparts(i), n)
                  IF (n > 0) THEN
                     cline(jline:jline + 2 + n) = " " // char(64 + i) // "=" // Cparts(i)(1:n)
                     jline = jline + n + 3
                  END IF
               END DO
               WRITE(MUnit, 99002) cline
               99002 FORMAT(/, " Pathname Parts: ", a)
               WRITE(MUnit, 99003)
               99003 FORMAT(" No Data Compression Method Set.", /)
               EXIT Loop_1_1
            END IF
         END IF

         CALL zprtc(MUnit, ilbuff, next)

         !     ENDLOOP
         jnext = ilbuff(next)
         IF (.NOT.(Lall)) EXIT Loop_1_1
      END DO Loop_1_1

   END IF

   RETURN

END SUBROUTINE zprtci
