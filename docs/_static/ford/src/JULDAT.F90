SUBROUTINE juldat(Jul, Istyle, Cdate, Ndate)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN) :: Jul
   INTEGER, INTENT(INOUT) :: Istyle
   CHARACTER(*) :: Cdate
   INTEGER, INTENT(INOUT) :: Ndate
   !
   ! Local variable declarations
   !
   INTEGER :: i, iday, ierr, imon, iyr
   INTEGER, EXTERNAL :: jliymd
   EXTERNAL ymddat
   !
   ! End of declarations
   !

   !     Converts an HEC style julian date (days since Dec 31, 1899),
   !     Into a character date of various styles, as shown below

   !     Input:
   !        JUL:  The julian date, in days since Dec 31, 1899
   !     Output:
   !        CDATE:  A character variable to contain the date (should be
   !                long enough to hold the date
   !        NDATE:  The number of characters in CDATE

   !  ISTYLE  Form   ISTYLE   Form      ISTYLE   Form      ISTYLE   Form
   !      LC, 4 CH YR       LC, 2 CH YR     UC, 4 CH YR      UC, 2 CH YR
   !  0:  June 2, 1985  10:  June 2, 85  100:  JUNE 2, 1985  110:  JUNE 2,
   !  1:  Jun 2, 1985   11:  Jun 2, 85   101:  JUN 2, 1985   111:  JUN 2, 8
   !  2:  2 June 1985   12:  2 June 85   102:  2 JUNE 1985   112:  2 JUNE 8
   !  3:  June 1985     13:  June 85     103:  JUNE 1985     113:  JUNE 85
   !  4:  02Jun1985     14:  02Jun85     104:  02JUN1985     114:  02JUN85
   !  5:  2Jun1985      15:  2Jun85      105:  2JUN1985      115:  2JUN85
   !  6:  Jun1985       16:  Jun85       106:  JUN1985       116:  JUN85
   !  7:  02 Jun 1985   17:  02 Jun 85   107:  02 JUN 1985   117:  02 JUN 8
   !  8:  2 Jun 1985    18:  2 Jun 85    108:  2 JUN 1985    118:  2 JUN 85
   !  9:  Jun 1985      19:  Jun 85      109:  JUN 1985      119:  JUN 85

   !     ISTYLE=-1:  CDATE = 6/2/85       ISTYLE=-11:  CDATE = 06/02/85
   !     ISTYLE=-2:  CDATE = 6-2-85       ISTYLE=-12:  CDATE = 06-02-85

   !     If ISTYLE is zero, it defaults to style 1.

   i = jliymd(Jul, iyr, imon, iday)
   CALL ymddat(iyr, imon, iday, Istyle, Cdate, Ndate, ierr)

END SUBROUTINE juldat
