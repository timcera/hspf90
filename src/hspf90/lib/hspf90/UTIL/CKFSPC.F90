!

SUBROUTINE ckfspc(Tlen, Tstr, Namlen, Names, Mxstln, Flnlen, Olen, Nfiles, Strmat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxstln
   INTEGER, INTENT(IN) :: Tlen
   CHARACTER(78), INTENT(IN) :: Tstr
   INTEGER, INTENT(IN) :: Namlen
   CHARACTER(80), INTENT(IN) :: Names
   INTEGER, INTENT(IN) :: Flnlen
   INTEGER, INTENT(OUT) :: Olen
   INTEGER, INTENT(OUT) :: Nfiles
   CHARACTER(1), INTENT(OUT), DIMENSION(Mxstln) :: Strmat
   !
   ! Local variable declarations
   !
   LOGICAL :: exists, matches_user
   INTEGER :: i, item_end, item_len, item_start, j, out_pos, path_len
   CHARACTER(64) :: ifname, item, path, wrkdir
   EXTERNAL qfdprs
   !
   ! End of declarations
   !
   ! Standard Fortran has no portable directory enumeration or wildcard API.
   ! Match only exact names from the supplied list and verify them with INQUIRE.

   Olen = 0
   Nfiles = 0
   Strmat = " "
   ifname = " "
   wrkdir = " "

   IF (Tlen > 0) CALL qfdprs(Tstr, wrkdir, ifname)

   item_start = 1
   Loop_1_1: DO WHILE (item_start <= Namlen .AND. Namlen > 0)
      item_end = index(Names(item_start:Namlen), ",")
      IF (item_end > 0) THEN
         item_end = item_start + item_end - 2
      ELSE
         item_end = Namlen
      END IF

      item = " "
      IF (item_end >= item_start) item = Names(item_start:item_end)
      item_len = len_trim(item)
      matches_user = Tlen == 0 .OR. trim(item) == trim(ifname)
      IF (matches_user .AND. item_len > 0) THEN
         path = " "
         path_len = len_trim(wrkdir)
         IF (path_len <= 0) THEN
            path = trim(item)
         ELSE IF (path_len + item_len <= len(path)) THEN
            path = trim(wrkdir) // trim(item)
         END IF

         IF (len_trim(path) > 0) THEN
            INQUIRE(FILE=trim(path), EXIST=exists)
            IF (exists) THEN
               out_pos = Nfiles * Flnlen + 1
               IF (out_pos + Flnlen - 1 <= Mxstln) THEN
                  DO i = 1, min(item_len, Flnlen)
                     Strmat(out_pos + i - 1) = item(i:i)
                  END DO
               END IF
               Nfiles = Nfiles + 1
            END IF
         END IF
      END IF

      IF (item_end >= Namlen) EXIT Loop_1_1
      item_start = item_end + 2
   END DO Loop_1_1

   IF (Namlen == 0 .AND. Tlen > 0) THEN
      INQUIRE(FILE=trim(Tstr), EXIST=exists)
      IF (exists .AND. Flnlen > 0 .AND. Flnlen <= Mxstln) THEN
         DO j = 1, min(len_trim(ifname), Flnlen)
            Strmat(j) = ifname(j:j)
         END DO
         Nfiles = 1
      END IF
   END IF

   IF (Flnlen > 0) Olen = min(Nfiles * Flnlen, Mxstln)
END SUBROUTINE ckfspc
