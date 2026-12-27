FUNCTION tabrec(Keyst, Keynd, Tabnm1, Tabsub, Optno, Messu, Msgfl, Ecount)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Find the record in ucifl which contains information
   !     pertaining to a specified optno, given the starting
   !     and ending keys to the table.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   CHARACTER(1), INTENT(IN), DIMENSION(12) :: Tabnm1
   INTEGER, INTENT(IN) :: Tabsub
   INTEGER, INTENT(IN) :: Optno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KEYST  - starting record number
   !     KEYND  - ending record number
   !     TABNM1 - table name
   !     TABSUB - table subscript
   !     OPTNO  - operation number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     ECOUNT - count(s) of specific errors

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: findfg, i0, i12, key, opfst, oplst, sclu, sgrp
   CHARACTER(80) :: ucibf

   !  + + + FUNCTIONS + + +
   INTEGER :: tabrec

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getuci, omsg, omstc, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i12 = 12
   tabrec = 0
   sclu = 213

   IF (Keyst > 0) THEN
      !       table is in user's control input, read past table header

      key = Keyst
      CALL getuci(i0, key, ucibf)
      findfg = 0
      Loop_1_1: DO

         !       whiledo key<> keynd and findfg= 0
         IF (key/=Keynd) THEN
            !           not at end of table yet
            READ(ucibf, 99001, ERR=10) opfst, oplst

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(2I5)
            GOTO 20
            !             error - read error in line in first ten characters
            10 opfst = 0
            oplst = 0
            CALL omstc(i12, Tabnm1)
            CALL omsti(Tabsub)
            sgrp = 3
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)

            !             handle blank oplst field
            20 IF (oplst == 0) oplst = opfst

            !           check validity of opfst,oplst range
            IF (opfst <= 0) THEN
               !             error - opfst must be positive
               CALL omstc(i12, Tabnm1)
               CALL omsti(Tabsub)
               CALL omsti(opfst)
               sgrp = 1
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               opfst = oplst
            END IF

            IF (oplst < opfst) THEN
               !             error - oplst must be >= opfst
               CALL omstc(i12, Tabnm1)
               CALL omsti(Tabsub)
               CALL omsti(oplst)
               CALL omsti(opfst)
               sgrp = 2
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
            END IF

            !           check optno against these values
            IF (Optno >= opfst .AND. Optno <= oplst) THEN
               !             found the record
               findfg = 1
               tabrec = key
            END IF
            !             next record
            IF (findfg == 0) CALL getuci(i0, key, ucibf)
         END IF
         IF (key == Keynd .OR. findfg/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END FUNCTION tabrec
