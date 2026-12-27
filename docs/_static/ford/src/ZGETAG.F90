SUBROUTINE zgetag(Ifltab, Cpath, Ctag)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: ktags, &
         kseqno
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*) :: Cpath
   CHARACTER(*) :: Ctag
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: c
   INTEGER :: i, iloc, istat, j, jval, k, n
   INTEGER, DIMENSION(6) :: ibpart, iepart, ilpart
   INTEGER, EXTERNAL :: iscan
   EXTERNAL remblk, zupath
   !
   ! End of declarations
   !

   !     Generate a tag for ZWRITE
   !     If a tag scheme is set use that.
   !     If not, use a capital T followed by the sequence number.

   !     Written by Bill Charley at HEC, 1989

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   Ctag = " "

   IF (Ifltab(KTags) > 0) THEN
      !     Tag scheme used
      c = " "
      CALL zupath(Cpath, ibpart, iepart, ilpart, istat)

      DO i = 1, 8
         iloc = ((i - 1) * 2) + KTags
         jval = Ifltab(iloc)

         IF (jval > 6) THEN
            c(i:i) = char(jval)

         ELSE IF (jval > 0) THEN
            IF (Ifltab(iloc + 1) <= ilpart(jval)) THEN
               j = ibpart(jval) + Ifltab(iloc + 1) - 1
               c(i:i) = Cpath(j:j)
            END IF

         ELSE IF ((jval < 0) .AND. (jval > -7)) THEN
            jval = abs(jval)
            k = iscan(Cpath, ibpart(jval), ilpart(jval), " -@&_+.:;", 1, 9, j)
            IF (k > 0) THEN
               k = k + Ifltab(iloc + 1) - 1
               IF (k < iepart(jval)) c(i:i) = Cpath(k + 1:k + 1)
            END IF

         END IF

      END DO

   ELSE

      !     Use the sequence number
      Ifltab(KSeqno) = Ifltab(KSeqno) + 1
      c = "T"
      WRITE(c(2:), "(I7)") Ifltab(KSeqno)
   END IF

   CALL remblk(c, Ctag, n)

END SUBROUTINE zgetag
