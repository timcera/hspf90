SUBROUTINE zgetci(Ifltab, Cparti, Jcomp, Dbase, Ldbase, Ldhigh, Npre)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kcompi, &
         kcompn, &
         kcomp
   USE hec_zdssnz_state, ONLY: ncomp
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   CHARACTER(*), DIMENSION(6) :: Cparti
   INTEGER, INTENT(OUT) :: Jcomp
   REAL, INTENT(OUT) :: Dbase
   LOGICAL, INTENT(OUT) :: Ldbase
   LOGICAL, INTENT(OUT) :: Ldhigh
   INTEGER, INTENT(OUT) :: Npre
   !
   ! Local variable declarations
   !
   REAL :: base
   CHARACTER(32), DIMENSION(6) :: cpartf
   INTEGER :: i, ibase, icpos, ipart, ipos, isize, iskm, jnext, n, nbytes, nparts, npr
   INTEGER(KIND=INT32) :: iadd, next
   INTEGER, DIMENSION(6) :: ilenf, ileni, iwild
   LOGICAL :: lfind
   EXTERNAL chgtyp, chrlnb, gethol, holchr, zgtrec
   !
   ! End of declarations
   !

   !     Determine if data for this pathname, based on its pathname parts,
   !     should be compressed by default.  This routine reads the default
   !     compression information block from the file, then checks the
   !     pathname parts from that block.  If it is found, JCOMP is
   !     returned with a positive value (otherwise it is zero).

   !     Written by Bill Charley, HEC, August, 1989.

   !     INTEGER*6 IFLTAB(*), NEXT, IADD

   !     INTEGER IFLTAB(*)

   !     CPARTF are the parts set in the file,
   !     CPARTI are the parts being passed in.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSMZ

   IF (MLevel >= 10) WRITE(MUnit, 99001)
   99001 FORMAT(t5, "----DSS--- Entering ZGETCI")

   Jcomp = 0
   !     Use LFIND to determine if ZSETCI is calling to find location
   !     of compression information to delete or modify
   lfind = .FALSE.
   IF (Npre == -99) lfind = .TRUE.
   !     Is file compression information set?
   IF (Ifltab(KCompn)/=0) THEN

      isize = Ifltab(KCompn)
      icpos = 0

      !     Has the compression information been read yet?
      IF (Ifltab(KComp) == 0) CALL zgtrec(Ifltab, Ifltab(KComp), NComp, Ifltab(KCompi), .FALSE.)

      DO i = 1, 6
         CALL chrlnb(Cparti(i), ileni(i))
      END DO

      jnext = 1

      !     Loop through each set, comparing pathname parts
      !     LOOP
      !     IF (JNEXT.GT.IFLTAB(KCOMPN)) EXIT LOOP
      Loop_1_1: DO WHILE (jnext <= Ifltab(KCompn))

         next = KComp + jnext - icpos - 1
         IF (Ifltab(next) == 0) EXIT Loop_1_1

         IF (Ifltab(next) > NComp + icpos) THEN
            iadd = Ifltab(KCompi) + jnext - 1
            icpos = jnext - 1
            n = Ifltab(KCompn) - icpos
            isize = min(n, NComp)
            CALL zgtrec(Ifltab, Ifltab(KComp), isize, iadd, .FALSE.)
            next = KComp
         END IF

         !     Get compression scheme, base, etc. for this set
         CALL chgtyp(Ifltab(next + 1), base)
         CALL gethol(Ifltab(next + 2), 1, iskm)
         IF (iskm > 0) THEN
            CALL gethol(Ifltab(next + 2), 2, ibase)
            CALL gethol(Ifltab(next + 2), 3, nbytes)
            CALL gethol(Ifltab(next + 2), 4, npr)
            CALL gethol(Ifltab(next + 2), 5, nparts)
            !     (NPRE are offset by 50 so that negative
            !     numbers can be stored in one byte)
            npr = npr - 50

            !     Clear part lengths (-1 means part is not compared)
            DO i = 1, 6
               ilenf(i) = -1
               iwild(i) = 0
            END DO

            !     Get required parts and their lengths
            ipos = 6
            DO i = 1, nparts
               CALL gethol(Ifltab(next + 2), ipos, ipart)
               ipos = ipos + 1
               CALL gethol(Ifltab(next + 2), ipos, ilenf(ipart))
               ipos = ipos + 1
               IF (ilenf(ipart) > 0) THEN
                  CALL holchr(Ifltab(next + 2), ipos, ilenf(ipart), cpartf(ipart), 1)
                  ipos = ipos + ilenf(ipart)

                  !     Check for a wild character at then beginning of the part
                  IF (cpartf(ipart)(1:1) == "@") THEN
                     IF (.NOT.lfind) THEN
                        iwild(ipart) = 1
                        !     If this part is an @ only, don't check it.
                        IF (ilenf(ipart) == 1) ilenf(ipart) = -1
                     END IF
                  END IF

                  !     Check for a wild character at then end of the part (only)
                  IF (cpartf(ipart)(ilenf(ipart):ilenf(ipart)) == "@") THEN
                     IF (.NOT.lfind) THEN
                        iwild(ipart) = 2
                        ilenf(ipart) = ilenf(ipart) - 1
                     END IF
                  END IF

               END IF
            END DO

            !     Look for parts that don't match.  Go to next set if so.
            DO i = 1, 6
               !     Is this part set?
               IF (ilenf(i) >= 0) THEN

                  !     Does the compression part end in a wild character (@)?
                  IF (iwild(i) == 1) THEN
                     !     Yes.  Is the part less than the specified length?
                     IF (ileni(i) < ilenf(i) - 1) GOTO 20
                     !     Is the compression part zero length?
                     IF (ilenf(i) == 0) GOTO 20
                     !     Do the parts match up to the wild character?
                     IF (index(Cparti(i)(1:ileni(i)), cpartf(i)(2:ilenf(i))) == 0) GOTO 20

                     !     Does the compression part end in a wild character (@)?
                  ELSE IF (iwild(i) == 2) THEN
                     !     Yes.  Is the part less than the specified length?
                     IF (ileni(i) < ilenf(i)) GOTO 20
                     !     Is the compression part zero length?
                     IF (ilenf(i) == 0) GOTO 20
                     !     Do the parts match up to the wild character?
                     IF (Cparti(i)(1:ilenf(i))/=cpartf(i)(1:ilenf(i))) GOTO 20

                  ELSE
                     !     Parts must match identically.  Are the lengths the same?
                     IF (ileni(i)/=ilenf(i)) GOTO 20
                     IF (ileni(i) > 0) THEN
                        !     Are the parts the same?
                        IF (Cparti(i)(1:ileni(i))/=cpartf(i)(1:ileni(i))) GOTO 20
                     END IF
                  END IF

               END IF

            END DO

            !     Match Made!!
            Jcomp = iskm
            EXIT Loop_1_1
         END IF

         !     ENDLOOP
         20 jnext = Ifltab(next)
      END DO Loop_1_1
   END IF

   IF ((Jcomp == 2) .OR. (Jcomp == 3)) THEN
      Npre = npr
      IF (ibase == 1) THEN
         Dbase = base
         Ldbase = .TRUE.
      END IF
      IF (nbytes == 2) THEN
         Ldhigh = .TRUE.
      ELSE
         Ldhigh = .FALSE.
      END IF
   END IF

   IF (lfind) Npre = jnext

   IF (icpos/=0) Ifltab(KComp) = 0

   IF (MLevel >= 10) WRITE(MUnit, 99002) Jcomp, jnext
   99002 FORMAT(t5, "----DSS--- Exiting ZGETCI;  JCOMP:", i4, ",   Position:", i4)

END SUBROUTINE zgetci
