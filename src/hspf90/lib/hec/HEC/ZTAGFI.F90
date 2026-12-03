SUBROUTINE ztagfi(Ifltab, Ifun, Nrecs, Itag, Jhash)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kperm, &
         kfsize, &
         kreado, &
         ktagbk
   USE hec_zdssnz_state, ONLY: nperm, &
         ntagbk, &
         nsize
   USE hec_zdssiz_state, ONLY: izero, &
         jtagfl
   USE hec_zdssts_state, ONLY: ilbuff, &
         int32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(INOUT) :: Ifun
   INTEGER(KIND=INT32), INTENT(IN) :: Nrecs
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Itag
   INTEGER(KIND=INT32), INTENT(IN) :: Jhash
   !
   ! Local variable declarations
   !
   INTEGER :: i, iwrd, jsize
   INTEGER(KIND=INT32), SAVE :: iadd, itgadd
   INTEGER, SAVE :: ibpos
   INTEGER(KIND=INT32) :: iendad, irec, isize, itemp, jadd, jblcks, jnxadd, nadd, nblcks, npablk
   EXTERNAL zgetad, zgetrw, zgtrec, zmultu, zptrec
   !
   ! End of declarations
   !

   !     When a new catalog is generated, this subroutine writes
   !     to the DSS file records of pathname tags and their
   !     hash codes.  This allows one to quickly find a
   !     pathname given its tag.

   !     IFUN is the function to preform:
   !        -1:  Initialize
   !         0:  Insert a tag
   !         1:  Completion (tag given)
   !         2:  Completion (no tag given)

   !     Written by Bill Charley at HEC, January 1990.

   !ADD C.ZDSSKZ

   !ADD C.ZDSSNZ

   !ADD C.ZDSSIZ

   !ADD C.ZDSSTS

   !ADD C.ZDSSMZ

   !     INTEGER*6 IFLTAB(*), ITAG(*), IADD, NADD, JADD, JNXADD, JHASH
   !     INTEGER*6 ITGADD, IENDAD

   !     INTEGER IFLTAB(*), ITAG(*)

   IF (MLevel >= 11) WRITE(MUnit, 99001) Ifun, Jhash
   99001 FORMAT(t6, "-----DSS---Debug:  Enter ZTAGFI;  Function:", i3, ",  Hash:", i5)

   !     Bypass this routine if we are in a read-only state
   IF (Ifltab(KReado)/=1) THEN

      IF (Ifun < 0) THEN

         !     For a function of -1, the file is locked by ZCATFI
         !     ITGADD is the address of the first block
         !     IADD is the address of the current block,
         !     JADD points to the next block
         !     If an error occurs, set ITGADD to zero, so that a
         !     complete new tag-hash table will be built NEXT time

         itgadd = Ifltab(KTagbk)
         iadd = itgadd
         npablk = (NTagbk - 3) / 3
         nblcks = ((Nrecs - 1) / npablk) + 1
         !     If a block aready exists, get it and the number of records it has
         IF (iadd > 0) THEN
            CALL zgtrec(Ifltab, ilbuff, NTagbk, iadd, .FALSE.)
            jblcks = ((ilbuff(2) - 1) / npablk) + 1
            jadd = ilbuff(NTagbk)
         ELSE
            jblcks = 0
            jadd = 0
         END IF

         !     Reserve space at the end of the file for any additional blocks
         IF (nblcks > jblcks) THEN
            isize = (nblcks - jblcks) * NTagbk
            CALL zgetrw(Ifltab(KFsize), irec, iwrd)
            !     Adjust the file size so we start on a record boundary.
            IF (iwrd/=1) THEN
               !     Clear the end of file flag
               CALL zptrec(Ifltab, [IZero], 1, Ifltab(KFsize), .FALSE.)
               irec = irec + 1
               iwrd = 1
               CALL zgetad(Ifltab(KFsize), irec, iwrd)
            END IF
            IF (MLevel >= 12) WRITE(MUnit, 99002) isize, Ifltab(KFsize)
            99002 FORMAT(t12, "ZTAGFI:  Allocating hash-tag table size:", i10, "  at location:", &
                  i16)
            !     CALL ZPTREC (IFLTAB, IZERO, -ISIZE, IFLTAB(KFSIZE), .FALSE.)

            !     For MS-DOS, if the size to be allocated is greater than 30,000
            !     cycle through ZPTREC to avoid overflowing the INT*2 word (JSIZE)
            itemp = Ifltab(KFsize)
            NSize = isize
            Loop_1_1: DO
               IF (NSize > 30000) THEN
                  jsize = 30000
               ELSE
                  jsize = NSize
               END IF
               CALL zptrec(Ifltab, [IZero], -jsize, itemp, .FALSE.)
               NSize = NSize - jsize
               itemp = itemp + jsize
               IF (NSize <= 0) THEN

                  jnxadd = Ifltab(KFsize)
                  !     New tag-hash table?  If so, store at end of file.
                  IF (iadd == 0) THEN
                     itgadd = Ifltab(KFsize)
                     iadd = itgadd
                     jnxadd = jnxadd + NTagbk
                  END IF
                  Ifltab(KFsize) = Ifltab(KFsize) + isize
                  EXIT Loop_1_1
               END IF
            END DO Loop_1_1
         END IF

         !     Set the address of the first block to zero, in case the tag-
         !     hash table is not completed (i.e., an abort)
         Ifltab(KTagbk) = 0
         nadd = 1
         CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .TRUE.)

         !     Clear the buffer
         DO i = 1, NTagbk
            ilbuff(i) = 0
         END DO

         !     Store the tag-hash code flag, and the number of records in the
         !     file when this catalog was generated
         ilbuff(1) = JTagfl
         ilbuff(2) = Nrecs
         ibpos = 2
         !     Save the current file size to be sure we don't write beyond it.
         iendad = Ifltab(KFsize) - NTagbk

      ELSE IF ((Ifun == 0) .OR. (Ifun == 1)) THEN

         !     Yes.  Save the tag and hash code
         ibpos = ibpos + 1
         ilbuff(ibpos) = Itag(1)
         ibpos = ibpos + 1
         ilbuff(ibpos) = Itag(2)
         ibpos = ibpos + 1
         ilbuff(ibpos) = Jhash

         !     Do we need to dump this buffer (and we are not at EOF)?
         IF ((ibpos >= NTagbk - 3) .AND. (Ifun == 0)) THEN

            IF (MLevel >= 12) WRITE(MUnit, 99003) iadd
            99003 FORMAT(t11, "ZTAGFI:  Storing tag-hash block at address", i12)
            IF (jadd > 0) THEN
               ilbuff(NTagbk) = jadd
            ELSE
               ilbuff(NTagbk) = jnxadd
               jnxadd = jnxadd + NTagbk
            END IF

            CALL zmultu(Ifltab, .TRUE.)
            !     Be sure we don't write in space added to the file
            IF (iadd > iendad) itgadd = 0
            !     Store the full block
            IF ((iadd > 0) .AND. (itgadd > 0)) THEN
               CALL zptrec(Ifltab, ilbuff, NTagbk, iadd, .FALSE.)
               iadd = ilbuff(NTagbk)
            ELSE
               itgadd = 0
            END IF

            !     If the next block already exists, pick up the
            !     address of the subsequent block
            IF (jadd > 0) THEN
               IF ((iadd > 0) .AND. (itgadd > 0)) THEN
                  nadd = iadd + NTagbk - 1
                  CALL zgtrec(Ifltab, [jadd], 1, nadd, .FALSE.)
               ELSE
                  itgadd = 0
               END IF
            END IF

            CALL zmultu(Ifltab, .FALSE.)

            DO i = 1, NTagbk
               ilbuff(i) = 0
            END DO
            ilbuff(1) = JTagfl
            ibpos = 2

         END IF
      END IF

      IF ((Ifun == 1) .OR. (Ifun == 2)) THEN
         !     Lock the file, and read the root record
         CALL zmultu(Ifltab, .TRUE.)
         !     Is there a partial block that we need to store?
         IF (ibpos > 2) THEN
            IF (iadd > iendad) itgadd = 0
            ilbuff(NTagbk) = 0
            IF ((iadd > 0) .AND. (itgadd > 0)) THEN
               CALL zptrec(Ifltab, ilbuff, NTagbk, iadd, .FALSE.)
            ELSE
               itgadd = 0
            END IF
         END IF
         !     Store the address of the first block
         Ifltab(KTagbk) = itgadd
         nadd = 1
         CALL zptrec(Ifltab, Ifltab(KPerm), NPerm, nadd, .TRUE.)
         CALL zmultu(Ifltab, .FALSE.)
      END IF
   END IF

   IF (MLevel >= 11) WRITE(MUnit, 99004)
   99004 FORMAT(t6, "-----DSS---Debug:  Exit ZTAGFI")

END SUBROUTINE ztagfi
