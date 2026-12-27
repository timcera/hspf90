SUBROUTINE psfscn(Ival)
   USE hec_pchar_state, ONLY: cfunct, &
         ckey
   USE hec_pint_state, ONLY: nkey, &
         ikey
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ival
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: c
   CHARACTER(7) :: cf
   CHARACTER(20) :: cl
   INTEGER :: i, j, n
   !
   ! End of declarations
   !

   ! ------
   ! ------ Check if ival is neg., if so replace value with
   ! ------ the integer value of the function character
   ! ------ represented by the absolute value of IVAL
   ! ------ What that means is if IVAL is -36, then replace
   ! ------ IVAL with what ever is defined as a '$' in the functions.
   ! ------
   !ADD C.PCHAR
   !ADD C.PINT
   !ADD C.PFILES
   !ADD C.PNUMS
   !ADD C.PLFLAG
   ! ------

   ! ------
   !D    WRITE(3,*)' IVAL= ',IVAL
   !D    CALL WAITS ( 1.0 )
   IF (Ival < 0) THEN
      i = abs(Ival)
      c = char(i)
      ! ------
      DO j = 1, NKey
         ! ------
         IF (c == CKey(j)) THEN
            n = IKey(j)
            WRITE(cf, 99001) n
            99001 FORMAT("(BN,I", i1, ")")
            cl = CFunct(j)(1:n)
            READ(cl, FMT=cf, ERR=99999) Ival
            !D    WRITE(3,*)'C,CL,IVAL ',C,CL,IVAL,N
            RETURN
         END IF
         ! ------
      END DO
   END IF
   ! ------
   !D    WRITE(3,*)'C,CL,IVAL ',C,CL,IVAL,N,' 90-',CF
   99999 CONTINUE
END SUBROUTINE psfscn
