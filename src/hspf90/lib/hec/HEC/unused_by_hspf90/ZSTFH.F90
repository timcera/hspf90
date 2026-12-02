SUBROUTINE zstfh(Clabel, Citem, Nitem, Ihead, Khead, Nhead, Ierr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_word_state, ONLY: IWord
   USE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), DIMENSION(*) :: Clabel
   CHARACTER(*), DIMENSION(*) :: Citem
   INTEGER, INTENT(IN) :: Nitem
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ihead
   INTEGER, INTENT(INOUT) :: Khead
   INTEGER, INTENT(OUT) :: Nhead
   INTEGER, INTENT(OUT) :: Ierr
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: cbytes
   INTEGER :: i, ibeg, ibytes, iend, ilen, ipos, jbeg, jbytes, jend, jlen, nbytes, nh
   INTEGER(KIND=INT32), EXTERNAL :: intgr
   EXTERNAL chrflb, chrhol, holchr
   !
   ! End of declarations
   !

   !     Stuffs the Users header array with information.
   !     Each piece of information is to be identified by a label.
   !     This subroutine adds colons, simicolons, and transfers
   !     the data to hollerith (and keeps track of the number of
   !     bytes used).
   !     For example, if:
   !        CLABEL(1) = 'DATUM',     CITEM(1) = '1725.0'
   !        CLABEL(2) = 'TRANSFORM', CITEM(2) = 'LOGLOG'
   !     The header would contain:
   !        0032DATUM:1725.0; TRANSFORM:LOGLOG;

   !     The header is initialized by setting NHEAD to 0 on input.
   !     It is returned with the number to store.
   !     If NHEAD is not 0, information is appended to the header
   !     This subroutine can be called with arrays CLABEL and CITEM,
   !     or can be called several times, appending each time.

   !     Written by Bill Charley, HEC, 1989.

   !     INTEGER*6 IHEAD(*)

   !     INTEGER IHEAD(*)

   !ADD C.ZDSSMZ

   IF (MLevel >= 9) THEN
      WRITE(MUnit, 99001) Khead, Nhead, Nitem
      99001 FORMAT(t5, "-----DSS---- Enter ZSTFH;  KHEADU:", i6, ",  NHEADU:", i6, ",  NITEM:", i6)
      DO i = 1, Nitem
         WRITE(MUnit, 99002) i, Clabel(i), Citem(i)
         99002 FORMAT(" Number", i4, ",  Label: ", a, ",  Item: ", a)
      END DO
   END IF

   Ierr = 0
   IF (Nitem <= 0) THEN

      Ierr = 5
   ELSE

      IF (Nhead == 0) THEN
         !     Initialize the header
         nbytes = 0
      ELSE
         !     Append to the header:  get the current number of bytes
         CALL holchr(Ihead, 1, 4, cbytes, 1)
         nbytes = intgr(cbytes, 1, 4, Ierr)
         IF (Ierr/=0) THEN

            Ierr = 4
            GOTO 100
         END IF
      END IF

      DO i = 1, Nitem

         !     Compute the length of the label and the item
         CALL chrflb(Clabel(i), ibeg, iend)
         IF (ibeg == 0) GOTO 200
         ilen = iend - ibeg + 1
         CALL chrflb(Citem(i), jbeg, jend)
         IF (jbeg == 0) GOTO 300
         jlen = jend - jbeg + 1

         !     Compute the new length of the header
         ibytes = ilen + jlen + 3
         jbytes = nbytes + ibytes
         nh = (((jbytes - 1) / IWord(2)) + 1) + 1
         !     Is this less than the dimension of IHEAD?
         IF (nh > Khead) GOTO 400

         !     Now stuff the header
         ipos = nbytes + 1
         CALL chrhol(Clabel(i), ibeg, ilen, Ihead(2), ipos)
         ipos = ipos + ilen
         CALL chrhol(":", 1, 1, Ihead(2), ipos)
         ipos = ipos + 1
         CALL chrhol(Citem(i), jbeg, jlen, Ihead(2), ipos)
         ipos = ipos + jlen
         CALL chrhol("; ", 1, 2, Ihead(2), ipos)
         nbytes = jbytes
      END DO

      !     Update the number of bytes and the header length
      WRITE(cbytes, 99003) nbytes
      99003 FORMAT(i4.4)
      CALL chrhol(cbytes, 1, 4, Ihead, 1)
      Nhead = nh
   END IF

   100 IF (MLevel >= 9) WRITE(MUnit, 99004) Ierr, Nhead, (Ihead(i), i = 1, Nhead)
   !820  FORMAT (T5,'----Exit ZSTFH, STATUS:',I5,',  NHEAD:',I6,
   !    * ',  Header:',/,20(1X,12A8))
   !820  FORMAT (T5,'----Exit ZSTFH, STATUS:',I5,',  NHEAD:',I6,
   !    * ',  Header:',/,20(1X,12A6))
   99004 FORMAT(t5, "----Exit ZSTFH, STATUS:", i5, ",  NHEAD:", i6, ",  Header:", /, 20(1X, 18A4))
   RETURN

   200 Ierr = 1
   GOTO 100

   300 Ierr = 2
   GOTO 100

   400 Ierr = 3
   GOTO 100

END SUBROUTINE zstfh
