SUBROUTINE zustfh(Clabel, Citem, Nitem, Ipos, Ihead, Nhead, Ierr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssnz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT), DIMENSION(*) :: Clabel
   CHARACTER(*), DIMENSION(*) :: Citem
   INTEGER, INTENT(IN) :: Nitem
   INTEGER, INTENT(INOUT) :: Ipos
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ihead
   INTEGER, INTENT(INOUT) :: Nhead
   INTEGER, INTENT(OUT) :: Ierr
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: c
   CHARACTER(4) :: cbytes
   CHARACTER(60) :: cit, cl
   INTEGER :: i, ich, icount, iitem, ilabel, j, jitem, nbytes, nit, nl, nw
   INTEGER(KIND=INT32), EXTERNAL :: intgr
   LOGICAL :: label, lset
   EXTERNAL chrlnb, gethol, holchr
   !
   ! End of declarations
   !

   !     Unstuffs the Users header array.
   !     See the subroutine ZSTFH for a description of the header.

   !     To have ZUSTFH look for specific items, set the label
   !     names in CLABEL, and set NITEM to the number of items to
   !     search for.
   !     For example, if:
   !        CLABEL(1) = 'DATUM',
   !        CLABEL(2) = 'TRANSFORM',
   !        NITEM = 2
   !     ZUSTFH would search the header for those items.
   !     If an item is not found, CITEM for that label is blank filled.

   !     To get all items from the header, set NITEM to 0 and IPOS to 0.
   !     Create a loop calling ZSTUFH, getting a single lable and item
   !     on each call.  Exit the loop when IPOS is -1.  For example:
   !         NITEM = 0
   !         IPOS = 0
   !         LOOP
   !         CALL ZUSTFH (
   !         WRITE (6,10) CLABEL, CITEM
   !         EXIT LOOP IF (IPOS.LT.0)
   !         ENDLOOP

   !     If the header is not valid, IERR is returned as negative.

   !     Summarizing:  If NITEM .GE.1, IPOS is ignored and the header
   !                   is searched for the specified items.
   !                   If NITEM = 0, and IPOS = 0 for first call,
   !                   all header items will be retrieved by successive
   !                   calls.

   !     Written by Bill Charley, HEC, 1989.

   !     INTEGER*6 IHEAD(*)

   !     INTEGER IHEAD(*)

   !ADD C.ZDSSNZ

   !ADD C.ZDSSMZ

   Ierr = 0
   IF (Nhead <= 0) THEN

      Ierr = -1
   ELSE

      IF (Nitem == 0) THEN
         ilabel = len(Clabel(1))
         lset = .FALSE.
      ELSE
         lset = .TRUE.
         jitem = Nitem
         icount = 0
         DO j = 1, jitem
            Citem(j) = " "
         END DO
      END IF

      IF ((lset) .OR. (Ipos == 0)) THEN
         CALL holchr(Ihead, 1, 4, cbytes, 1)
         nbytes = intgr(cbytes, 1, 4, Ierr)
         IF (Ierr/=0) THEN
            Ierr = -1
            GOTO 100
         END IF
      END IF

      IF (nbytes <= 0) THEN

         Ierr = -2
      ELSE
         nw = ((nbytes - 1) / NCpw) + 2
         IF (Nhead < nw) THEN
            Ierr = -2
         ELSE

            iitem = len(Citem(1))
            cl = " "
            cit = " "
            nl = 0
            nit = 0
            label = .TRUE.

            !     This is essentially a do loop...
            IF ((lset) .OR. (Ipos == 0)) THEN
               i = 0
            ELSE
               i = Ipos
            END IF
            Loop_1_1: DO
               i = i + 1
               IF (i > nbytes) EXIT Loop_1_1

               CALL gethol(Ihead(2), i, ich)
               c = char(ich)

               IF (c == ";") THEN
                  i = i + 1

                  IF (lset) THEN
                     DO j = 1, jitem
                        CALL chrlnb(Clabel(j), ilabel)
                        IF (nl == ilabel) THEN
                           IF (Clabel(j)(1:nl) == cl(1:nl)) THEN
                              Citem(j) = cit
                              IF (nit > iitem) Ierr = 2
                              icount = icount + 1
                              IF (icount >= jitem) EXIT Loop_1_1
                           END IF
                        END IF
                     END DO

                     cl = " "
                     cit = " "
                     nl = 0
                     nit = 0
                     label = .TRUE.

                  ELSE
                     Clabel(1) = cl
                     Citem(1) = cit
                     IF ((nl > ilabel) .OR. (nit > iitem)) Ierr = 2
                     EXIT Loop_1_1
                  END IF

               ELSE IF (c == ":") THEN
                  label = .FALSE.

               ELSE IF (label) THEN
                  nl = nl + 1
                  IF (nl > 60) THEN

                     Ierr = 4
                     EXIT Loop_1_1
                  ELSE
                     cl(nl:nl) = c
                  END IF
               ELSE
                  nit = nit + 1
                  IF (nit > 60) THEN
                     Ierr = 4
                     EXIT Loop_1_1
                  ELSE
                     cit(nit:nit) = c
                  END IF

               END IF
            END DO Loop_1_1
         END IF
      END IF
   END IF
   !     end of do loop

   100 IF (.NOT.lset) THEN
      IF (i >= nbytes) THEN
         Ipos = -1
      ELSE
         Ipos = i
      END IF
   END IF
   RETURN

END SUBROUTINE zustfh
