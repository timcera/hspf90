!

SUBROUTINE dtinit
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDATE.INC'

   !     + + + PURPOSE + + +
   !     initialize date set data structure

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   NDate = 0

END SUBROUTINE dtinit


SUBROUTINE dtcnt(Dcnt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDATE.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Dcnt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     return number of date sets

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     DCNT  - number of date sets

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Dcnt = NDate

END SUBROUTINE dtcnt


SUBROUTINE dtadd(Dtbid, Dtid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDATE.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dtbid
   INTEGER, INTENT(INOUT) :: Dtid
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a new date set

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     DTBID - date set base id - default values for new date set
   !     DTID  - identifier of new date set

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Dtid = NDate + 1
   IF (Dtid <= MXDATE) THEN
      !       room for a new date set
      IF (Dtbid > 0 .AND. Dtbid <= NDate) THEN
         !         use base for date set defaults
         DAct(Dtid) = 0
         DAtetu(Dtid) = DAtetu(Dtbid)
         DAtets(Dtid) = DAtets(Dtbid)
         DAtagg(Dtid) = DAtagg(Dtbid)
         DO i = 1, 6
            SDate(i, Dtid) = SDate(i, Dtbid)
            EDate(i, Dtid) = EDate(i, Dtbid)
         END DO
         DO i = 1, 2
            SNsdat(i, Dtid) = SNsdat(i, Dtbid)
            SNedat(i, Dtid) = SNedat(i, Dtbid)
         END DO
         CDatid(Dtid) = "<COPY>"
      ELSE
         !         general defaults
         DAct(Dtid) = 0
         DAtetu(Dtid) = 1
         DAtets(Dtid) = 1
         DAtagg(Dtid) = 1
         DO i = 1, 6
            SDate(i, Dtid) = 0
            EDate(i, Dtid) = 0
         END DO
         DO i = 1, 2
            SNsdat(i, Dtid) = 0
            SNedat(i, Dtid) = 0
         END DO
         CDatid(Dtid) = "<COPY>"
      END IF
      !       update number of classes
      NDate = Dtid
   ELSE
      !       no room
      Dtid = 0
   END IF

END SUBROUTINE dtadd


SUBROUTINE dtdel(Dtdid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDATE.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dtdid
   !
   ! Local variable declarations
   !
   INTEGER :: i, id
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete a class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     DTDID - date set id to delete

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Dtdid > 0 .AND. Dtdid <= NDate) THEN
      !       the date set exists to delete
      IF (Dtdid < NDate) THEN
         !         move later date sets
         DO id = Dtdid, NDate - 1
            DAct(id) = DAct(id + 1)
            DAtetu(id) = DAtetu(id + 1)
            DAtets(id) = DAtets(id + 1)
            DAtagg(id) = DAtagg(id + 1)
            DO i = 1, 6
               SDate(i, id) = SDate(i, id + 1)
               EDate(i, id) = EDate(i, id + 1)
            END DO
            DO i = 1, 2
               SNsdat(i, id) = SNsdat(i, id + 1)
               SNedat(i, id) = SNedat(i, id + 1)
            END DO
            CDatid(id) = CDatid(id + 1)
         END DO
      END IF
      !       update number of date sets
      NDate = NDate - 1
   END IF

END SUBROUTINE dtdel


SUBROUTINE dtput(Dtid, Act, Cdsid, Lsdate, Ledate, Lssdat, Lsedat, Dttu, Dtts, Dtag)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDATE.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dtid
   INTEGER, INTENT(IN) :: Act
   CHARACTER(8), INTENT(IN) :: Cdsid
   INTEGER, INTENT(IN), DIMENSION(6) :: Lsdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Ledate
   INTEGER, INTENT(IN), DIMENSION(2) :: Lssdat
   INTEGER, INTENT(IN), DIMENSION(2) :: Lsedat
   INTEGER, INTENT(IN) :: Dttu
   INTEGER, INTENT(IN) :: Dtts
   INTEGER, INTENT(IN) :: Dtag
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     update general info in a date set

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     DTID   - date set to update
   !     ACT    - active/inactive flag
   !     CDSID  - character date set id
   !     LSDATE - starting date and time
   !     LEDATE - ending date and time
   !     LSSDAT - season starting date
   !     LSEDAT - season ending date
   !     DTTU   - date set time units
   !     DTTS   - date set time step
   !     DTAG   - date set aggrigation flag

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Dtid > 0 .AND. Dtid <= NDate) THEN
      !       the date set exists to update
      DAct(Dtid) = Act
      DAtetu(Dtid) = Dttu
      DAtets(Dtid) = Dtts
      DAtagg(Dtid) = Dtag
      DO i = 1, 6
         SDate(i, Dtid) = Lsdate(i)
         EDate(i, Dtid) = Ledate(i)
      END DO
      DO i = 1, 2
         SNsdat(i, Dtid) = Lssdat(i)
         SNedat(i, Dtid) = Lsedat(i)
      END DO
      CDatid(Dtid) = Cdsid
   END IF

END SUBROUTINE dtput


SUBROUTINE dtget(Dtid, Act, Cdsid, Lsdate, Ledate, Lssdat, Lsedat, Dttu, Dtts, Dtag)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDATE.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dtid
   INTEGER, INTENT(OUT) :: Act
   CHARACTER(8), INTENT(OUT) :: Cdsid
   INTEGER, INTENT(OUT), DIMENSION(6) :: Lsdate
   INTEGER, INTENT(OUT), DIMENSION(6) :: Ledate
   INTEGER, INTENT(OUT), DIMENSION(2) :: Lssdat
   INTEGER, INTENT(OUT), DIMENSION(2) :: Lsedat
   INTEGER, INTENT(OUT) :: Dttu
   INTEGER, INTENT(OUT) :: Dtts
   INTEGER, INTENT(OUT) :: Dtag
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get general info about a date set

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     DTID   - date set to update
   !     ACT    - active/inactive flag
   !     CDSID  - character date set id
   !     LSDATE - starting date and time
   !     LEDATE - ending date and time
   !     LSSDAT - season starting date
   !     LSEDAT - season ending date
   !     DTTU   - date set time units
   !     DTTS   - date set time step
   !     DTAG   - date set aggrigation flag

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Dtid > 0 .AND. Dtid <= NDate) THEN
      !       the date set exists
      Act = DAct(Dtid)
      Dttu = DAtetu(Dtid)
      Dtts = DAtets(Dtid)
      Dtag = DAtagg(Dtid)
      DO i = 1, 6
         Lsdate(i) = SDate(i, Dtid)
         Ledate(i) = EDate(i, Dtid)
      END DO
      DO i = 1, 2
         Lssdat(i) = SNsdat(i, Dtid)
         Lsedat(i) = SNedat(i, Dtid)
      END DO
      Cdsid = CDatid(Dtid)
   ELSE
      Act = 0
      Dttu = 1
      Dtts = 1
      Dtag = 1
      DO i = 1, 6
         Lsdate(i) = 0
         Ledate(i) = 0
      END DO
      DO i = 1, 2
         Lssdat(i) = 0
         Lsedat(i) = 0
      END DO
      Cdsid = " "
   END IF

END SUBROUTINE dtget


SUBROUTINE dtact(Actdt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDATE.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Actdt
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     find out which date set is currently active

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     ACTDT - number of active date set

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Actdt = 0
   IF (NDate > 0) THEN
      !       at least one date set exists
      i = 0
      Loop_1_1: DO
         !         chech each date set for active
         i = i + 1
         !           this date set is active
         IF (DAct(i) == 1) Actdt = i
         IF (Actdt/=0 .OR. i >= NDate) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE dtact


SUBROUTINE dtseta(Actdt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDATE.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Actdt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set this date set to active

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     ACTDT - number of active date set

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   DAct(Actdt) = 1

END SUBROUTINE dtseta


SUBROUTINE dtseti(Actdt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDATE.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Actdt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set this date set to inactive

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     ACTDT - number of inactive date set

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   DAct(Actdt) = 0

END SUBROUTINE dtseti
