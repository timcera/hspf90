SUBROUTINE getnxt(Optyp, Opid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CRIN1.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Optyp
   INTEGER, INTENT(INOUT) :: Opid
   !
   ! Local variable declarations
   !
   INTEGER :: ipos, lopid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     deterimine the id number of the next operation of the
   !     specified type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPTYP  - operation type 1-PERLND, 2-IMPLND, etc.
   !     OPID   - operation id number

   !     + + + COMMON BLOCKS- INTERP1 + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   lopid = 99999
   ipos = 0
   Loop_1_1: DO
      ipos = ipos + 1
      IF (OPntab(4, ipos) == Optyp) THEN
         !         type match
         IF (OPntab(3, ipos) > Opid) THEN
            !           might be next
            !             current next
            IF (OPntab(3, ipos) < lopid) lopid = OPntab(3, ipos)
         END IF
      END IF
      IF (ipos >= NOpns) THEN

         IF (lopid/=99999) THEN
            !       found a match
            Opid = lopid
         ELSE
            !       no match
            Opid = 0
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE getnxt


SUBROUTINE addopn(Optyp, Opid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CRIN1.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Optyp
   INTEGER, INTENT(IN) :: Opid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add an operation to the opntab

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPTYP  - operation type 1-PERLND, 2-IMPLND, etc.
   !     OPID   - operation id number

   !     + + + COMMON BLOCKS- INTERP1 + + +

   !     + + + END SPECIFICATIONS + + +

   NOpns = NOpns + 1
   OPntab(3, NOpns) = Opid
   OPntab(4, NOpns) = Optyp

END SUBROUTINE addopn


SUBROUTINE delopn(Optyp, Opid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CRIN1.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Optyp
   INTEGER, INTENT(IN) :: Opid
   !
   ! Local variable declarations
   !
   INTEGER :: ipos, j, lopid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete an operation from opntab

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPTYP  - operation type 1-PERLND, 2-IMPLND, etc.
   !     OPID   - operation id number

   !     + + + COMMON BLOCKS- INTERP1 + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   lopid = 99999
   ipos = 0
   Loop_1_1: DO
      ipos = ipos + 1
      IF (OPntab(4, ipos) == Optyp) THEN
         !         type match
         !           this is it
         IF (OPntab(3, ipos) == Opid) lopid = ipos
      END IF
      IF (ipos >= NOpns) THEN

         IF (lopid/=99999) THEN
            !       found a match, delete it
            IF (lopid < NOpns) THEN
               DO ipos = lopid, NOpns - 1
                  DO j = 1, 20
                     OPntab(j, ipos) = OPntab(j, ipos + 1)
                  END DO
               END DO
            END IF
            NOpns = NOpns - 1
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE delopn
