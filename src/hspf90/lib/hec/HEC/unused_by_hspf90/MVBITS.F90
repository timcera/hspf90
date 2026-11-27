SUBROUTINE mvbits(Iw, Ib, Nb, Jw, Jb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iw
   INTEGER, INTENT(IN) :: Ib
   INTEGER, INTENT(IN) :: Nb
   INTEGER, INTENT(INOUT) :: Jw
   INTEGER, INTENT(IN) :: Jb
   !
   ! Local variable declarations
   !
   INTEGER :: iloc, imask, kindex
   !
   ! End of declarations
   !

   !     ****************************************************************
   !     *                                                              *
   !     *   SUBROUTINE: MVBITS  (MOVE BITS)                            *
   !     *   AUTHOR: DANIEL EDWARDS                                     *
   !     *   DATE: 7 JULY 1986                                          *
   !     *                                                              *
   !     *   AS A MIL-STD-1753 STANDARD EXTENSION TO THE ANSI 77 STAN-  *
   !     *   DARD, THE BIT MOVE SUBROUTINE MOVES NB BITS FROM POSITIONS *
   !     *   IB THROUGH IB+NB-1 OF ARGUMENT IW TO POSITIONS JB THROUGH  *
   !     *   JB+NB-1 OF ARGUMENT JW.  THE PORTION OF ARGUMENT JW NOT    *
   !     *   AFFECTED BY THE MOVEMENT OF BITS REMAINS UNCHANGED.  ALL   *
   !     *   ARGUMENTS ARE INTEGER EXPRESSIONS, EXCEPT JW, WHICH MUST   *
   !     *   BE A VARIABLE OR ARRAY ELEMENT.  ARGUMENTS IW AND JW ARE   *
   !     *   PERMITTED TO BE THE SAME NUMERIC STORAGE UNIT.  THE VALUES *
   !     *   OF IB+NB AND JB+NB MUST BE LESS THAN OR EQUAL TO THE       *
   !     *   LENGTHS OF IW AND JW RESPECTIVELY.                         *
   !     *                                                              *
   !     *   IN SUMMARY:                                                *
   !     *      IW ===> WORD WHICH CONTAINS THE BITS TO BE COPIED OR    *
   !     *              MOVED (IW REMAINS UNCHANGED).                   *
   !     *      IB ===> LOCATION OF BEGINNING BIT IN IW TO BE MOVED.    *
   !     *      NB ===> NUMBER OF BITS TO MOVE.                         *
   !     *      JW ===> WORD WHICH WILL RECEIVE THE MOVED BITS FROM IW  *
   !     *              (ALL OTHER BITS REMAIN UNCHANGED).              *
   !     *      JB ===> LOCATION OF BEGINNING BIT IN JW WHERE THE BITS  *
   !     *              WILL BE RECIVED.                                *
   !     *                                                              *
   !     ****************************************************************

   !     CLEAR IMASK BY SETTING ALL BITS EQUAL TO 0.

   imask = 0

   !     CREATE WINDOW IN MASK CORRESPONDING TO IB THROUGH IB+NB-1
   !     BY SETTING THOSE BITS TO 1.

   DO kindex = 1, Nb
      iloc = Ib + kindex - 1
      imask = ibset(imask, iloc)
   END DO

   !     PUT BITS TO BE MOVED INTO THE WINDOW OF IMASK BY PERFORMING
   !     A LOGICAL 'AND' BETWEEN IMASK AND IW.

   imask = iand(imask, Iw)

   !     SHIFT WINDOW OF IMASK CONTAINING IMAGE SO THAT IT CORRESPONDS
   !     TO JB THROUGH JB+NB-1 IN JW.

   imask = ishft(imask, (Jb - Ib))

   !     BLANK OUT SOME SPACE WITH 0 BITS IN JW CORRESPONDING TO
   !     JB THROUGH JB+NB-1.

   DO kindex = 1, Nb
      iloc = Jb + kindex - 1
      Jw = ibclr(Jw, iloc)
   END DO

   !     COMBINE IMASK AND JW SO THE INFORMATION IN IMASK SLIDES INTO
   !     THE SPACE IN JW WITHOUT TOUCHING THE REST OF JW.

   Jw = ior(Jw, imask)

END SUBROUTINE mvbits
