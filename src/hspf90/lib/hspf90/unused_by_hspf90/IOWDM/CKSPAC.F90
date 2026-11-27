!

SUBROUTINE ckspac(messfl, lpth, pthnam, nsa, nsp, ndp, ndn, nup, retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: lpth
   INTEGER, INTENT(IN) :: messfl
   CHARACTER(8), INTENT(IN), DIMENSION(lpth) :: pthnam
   INTEGER, INTENT(IN) :: nsa
   INTEGER, INTENT(IN) :: nsp
   INTEGER, INTENT(IN) :: ndp
   INTEGER, INTENT(IN) :: ndn
   INTEGER, INTENT(IN) :: nup
   INTEGER, INTENT(OUT) :: retc
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: sclu
   INTEGER :: sgrp
   EXTERNAL ckspce, prntxt, zwnsop
   !
   ! End of declarations
   !
   !     This subroutine checks that the values specified for data-set
   !     space allocation are valid.  If not, a warning message is
   !     printed to the screen.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     LPTH   - length of path name
   !     PTHNAM - window paths, keypath to this window
   !     NSA    - number of search attributes
   !     NSP    - space for search attributes, note that the space for
   !              attributes must be at least as large as the number of
   !              attributes.  Some attributes (ie staid, stanam) require
   !              extra space.
   !     NDP    - space for data group pointers
   !     NDN    - number of down pointers to data sets
   !     NUP    - number of up pointers to data sets
   !     RETC   - return code
   !                 0 - numbers look ok
   !              -140 - problem with number of attributes or data groups
   !              -141 - number of attributes exceeds space for attributes
   !              -142 - total space too big
   !              -143 - number of attributes exceeds space for attributes
   !                     and total space too big

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA sclu/49/

   !     + + + END SPECIFICATIONS + + +

   CALL ckspce(nsa, nsp, ndp, ndn, nup, retc)
   IF (retc/=0) THEN
      !       problem with space allocation
      IF (-144 <= retc .AND. retc <= -141) THEN
         !         error is within expected range
         sgrp = -retc
      ELSE
         !         error not in expected range, use default
         sgrp = 144
      END IF
      CALL zwnsop(lpth, pthnam)
      CALL prntxt(messfl, sclu, sgrp)
   END IF

END SUBROUTINE ckspac


SUBROUTINE ckspce(nsa, nsp, ndp, ndn, nup, retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: nsa
   INTEGER, INTENT(IN) :: nsp
   INTEGER, INTENT(IN) :: ndp
   INTEGER, INTENT(IN) :: ndn
   INTEGER, INTENT(IN) :: nup
   INTEGER, INTENT(OUT) :: retc
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: ndpmn, ndpmx, nsamn, nsamx, spacat, spacmx
   INTEGER :: space
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This subroutine checks that the values specified for data-set
   !     space allocation are valid.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NSA    - number of search attributes
   !     NSP    - space for search attributes, note that the space for
   !              attributes must be at least as large as the number of
   !              attributes.  Some attributes (ie staid, stanam) require
   !              extra space.
   !     NDP    - space for data group pointers
   !     NDN    - number of down pointers to data sets
   !     NUP    - number of up pointers to data sets
   !     RETC   - return code
   !                 0 - numbers look ok
   !              -141 - numbers of attributes and data groups ok, but more
   !                     attribute space requested then can be used
   !              -142 - problem with number of attributes or data groups
   !              -143 - number of attributes exceeds space for attributes
   !              -144 - total space too big

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     SPACMX - maximum space available for attributes, data group
   !              pointers, and up & down data-set pointers
   !              fixed space required for pointers and counters
   !                 12 = 1-12 pointers
   !                  2 = counts for up and down data set pointers
   !                  4 = attr count & pointer, data count & pointer
   !                 ?? = minimum space required for first data group
   !                 --
   !                 18
   !              spacmx = record size - fixed space - first data blocks
   !                     = 512 - 18 - 20 = 474
   !     SPACAT - extra space that might be needed for attribute arrays
   !              staid (3), stanam (11), descrp (19), agency (1)
   !              grpnam (1), gucode (1)
   !              36 is about 40
   !     NSAMN  - minimum value for number of search attributes (NSA)
   !     NSAMX  - maximum value for number of search attributes (NSA)
   !     NDPMN  - minimum value for number of data groups (NDP)
   !     NDPMX  - maximum value for number of data groups (NDP)
   !     SPACE  - space allocated for attributes, data group pointers,
   !              and up & down data-set pointers
   !                ndn = down data set pointers
   !                nup = up data set pointers
   !              2*nsa = attribute indexes and pointers
   !                nsp = space for attributes
   !                ndp = data group pointers

   !     + + + DATA INITIALIZASTIONS + + +
   !                     attributes   data groups
   DATA spacmx, spacat, nsamn, nsamx, ndpmn, ndpmx/474, 40, 8, 150, 1, 400/

   !     + + + END SPECIFICATIONS + + +

   !     calculate space requested
   space = 2 * nsa + nsp + ndp + ndn + nup

   !     is there enough room?
   IF (space > spacmx) THEN
      !       total space is too big
      retc = -144
      !       total space is small enough
   ELSE IF (nsp < nsa) THEN
      !         number of attributes exceeds space for attributes
      retc = -143
      !         enough space for the number of attributes
   ELSE IF (nsamn > nsa .OR. nsa > nsamx .OR. ndpmn > ndp .OR. ndp > ndpmx) THEN
      !           problem with number of attributes or data groups
      retc = -142
      !           number of attributes and data groups ok
   ELSE IF (nsp <= nsa + spacat) THEN
      !             reasonable amount of space for number of attributes
      retc = 0
   ELSE
      !             requested more attribute space then can be used
      retc = -141
   END IF

END SUBROUTINE ckspce
