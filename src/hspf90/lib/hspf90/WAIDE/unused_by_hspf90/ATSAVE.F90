!

SUBROUTINE svatr1(Messfl, Sclu, Sgrp, Wdmsfl, Ot, Cntdsn, Dsn, Index, Atname, Attr1, Rtcmnd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXCNT = 100
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cntdsn
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Ot
   INTEGER, INTENT(IN), DIMENSION(Cntdsn) :: Dsn
   INTEGER, INTENT(IN) :: Index
   CHARACTER(6), INTENT(IN) :: Atname
   REAL, INTENT(IN), DIMENSION(Cntdsn) :: Attr1
   INTEGER, INTENT(OUT) :: Rtcmnd
   !
   ! Local variable declarations
   !
   INTEGER :: i, retc1, retcnt
   INTEGER, SAVE :: len1, len2
   INTEGER, DIMENSION(2, MAXCNT) :: report
   EXTERNAL q2edit, q2init, q2seti, wdbsar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Saves the array of attributes in attribute attr for each of
   !     the data sets in dsn.  An error message is written to file
   !     unit OT for each attribute that was not successfully added
   !     to a data set.  If sclu > 0, an error message is written to
   !     the screen for the first 100 data sets that had problems.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - >0 - message file cluster
   !              =0 - no screen io
   !     SGRP   - message file cluster number
   !     WDMSFL - Fortran unit number of wdm file
   !     OT     - Fortran unit number for error messages
   !     CNTDSN - number of data sets
   !     DSN    - array of data sets to save attributes
   !     INDEX  - index number of attribute
   !     ATNAME - name of attribute
   !     ATTR1  - attribute
   !     RTCMND - return code
   !               0 - everything successful
   !               1 - user responded Accept to error warning
   !               2 - user responded Prev to error warning
   !              -1 - user responded Oops to error warning

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     RETC1  - return code
   !                0 - successful
   !              -81 - data set does not exist
   !             -103 - no room on label for attribute
   !             -104 - data present, can't update attribute
   !             -105 - attribute not allowed for this type data set
   !             -109 - incorrect real value for attribute

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA len1, len2/1, 2/

   !     + + + END SPECIFICATIONS + + +

   retcnt = 0
   Rtcmnd = 0
   DO i = 1, Cntdsn
      !       save attributes to data set
      CALL wdbsar(Wdmsfl, Dsn(i), Messfl, Index, len1, Attr1(i), retc1)
      IF (retc1/=0) THEN
         !         problem putting attributes on wdm
         WRITE(Ot, 99001) Dsn(i), Index, Atname, Attr1(i), retc1

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(" *** Error writing attribute to wdm file", /, "           dsn =", i10, /, &
               &"         index =", i10, /, "          name =", 4X, a6, /, "         value =", &
               & f10.2, /, "        retcod =", i10)
         IF (retcnt < MAXCNT) THEN
            retcnt = retcnt + 1
            report(1, retcnt) = Dsn(i)
            report(2, retcnt) = retc1
         END IF
      END IF
   END DO

   IF (retcnt >= 1 .AND. Sclu > 0) THEN
      !       problem with attributes, warn user
      CALL q2init(Messfl, Sclu, Sgrp)
      CALL q2seti(len2, retcnt, report)
      CALL q2edit(retcnt, Rtcmnd)
   END IF

END SUBROUTINE svatr1


SUBROUTINE svatr2(Messfl, Sclu, Sgrp, Wdmsfl, Ot, Cntdsn, Dsn, Index, Atname, Attr1, Attr2, &
      & Rtcmnd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXCNT = 100
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cntdsn
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER :: Wdmsfl
   INTEGER, INTENT(IN) :: Ot
   INTEGER, DIMENSION(Cntdsn) :: Dsn
   INTEGER, DIMENSION(2) :: Index
   CHARACTER(6), INTENT(IN), DIMENSION(2) :: Atname
   REAL, DIMENSION(Cntdsn) :: Attr1
   REAL, DIMENSION(Cntdsn) :: Attr2
   INTEGER :: Rtcmnd
   !
   ! Local variable declarations
   !
   INTEGER :: i, retc1, retc2, retcnt
   INTEGER, SAVE :: len1, len3
   INTEGER, DIMENSION(3, MAXCNT) :: report
   EXTERNAL q2edit, q2init, q2seti, wdbsar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Saves the 2 arrays of attributes in attributes index(1) and index(2)
   !     for each of the data sets in dsn.  An error message is written
   !     to file unit OT for each attribute that was not successfully
   !     added to a data set.  If sclu > 0, an error message is written to
   !     the screen for the first 100 data sets that had problems.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - >0 - message file cluster
   !              =0 - no screen io
   !     SGRP   - message file cluster number
   !     WDMSFL - Fortran unit number of wdm file
   !     OT     - Fortran unit nuber for error messages
   !     CNTDSN - number of data sets
   !     DSN    - array of data sets to save attributes
   !     INDEX  - array of attribute index numbers
   !     ATNAME - array of attribute names
   !     ATTR1  - first attribute
   !     ATTR2  - second attribute
   !     RTCMND - return code
   !               0 - everything successful
   !               1 - user responded Accept to error warning
   !               2 - user responded Prev to error warning
   !              -1 - user responded Oops to error warning

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     RET__  - return code for RETC1 and RETC2
   !                0 - successful
   !              -81 - data set does not exist
   !             -103 - no room on label for attribute
   !             -104 - data present, can't update attribute
   !             -105 - attribute not allowed for this type data set
   !             -109 - incorrect real value for attribute

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA len1, len3/1, 3/

   !     + + + END SPECIFICATIONS + + +

   retcnt = 0
   Rtcmnd = 0
   DO i = 1, Cntdsn
      !       save attributes to data set
      CALL wdbsar(Wdmsfl, Dsn(i), Messfl, Index(1), len1, Attr1(i), retc1)
      IF (retc1/=0) WRITE(Ot, 99001) Dsn(i), Index(1), Atname(1), Attr1(i), retc1
      CALL wdbsar(Wdmsfl, Dsn(i), Messfl, Index(2), len1, Attr2(i), retc2)
      IF (retc2/=0) WRITE(Ot, 99001) Dsn(i), Index(2), Atname(2), Attr2(i), retc2
      IF (retcnt < MAXCNT .AND. (retc1/=0 .OR. retc2/=0)) THEN
         !         problem putting attributes on wdm
         retcnt = retcnt + 1
         report(1, retcnt) = Dsn(i)
         report(2, retcnt) = retc1
         report(3, retcnt) = retc2
      END IF
   END DO

   IF (retcnt >= 1 .AND. Sclu > 0) THEN
      !       problem with attributes, warn user
      CALL q2init(Messfl, Sclu, Sgrp)
      CALL q2seti(len3, retcnt, report)
      CALL q2edit(retcnt, Rtcmnd)
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(" *** Error writing attribute to wdm file", /, "           dsn =", i10, /, &
         &"         index =", i10, /, "          name =", 4X, a6, /, "         value =", &
         & f10.2, /, "        retcod =", i10)

END SUBROUTINE svatr2


SUBROUTINE svatr3(Messfl, Sclu, Sgrp, Wdmsfl, Ot, Cntdsn, Dsn, Index, Atname, Attr1, Attr2, Attr3, &
      & Rtcmnd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXCNT = 100
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cntdsn
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER :: Wdmsfl
   INTEGER, INTENT(IN) :: Ot
   INTEGER, DIMENSION(Cntdsn) :: Dsn
   INTEGER, DIMENSION(3) :: Index
   CHARACTER(6), INTENT(IN), DIMENSION(3) :: Atname
   REAL, DIMENSION(Cntdsn) :: Attr1
   REAL, DIMENSION(Cntdsn) :: Attr2
   REAL, DIMENSION(Cntdsn) :: Attr3
   INTEGER :: Rtcmnd
   !
   ! Local variable declarations
   !
   INTEGER :: i, retc1, retc2, retc3, retcnt
   INTEGER, SAVE :: len1, len4
   INTEGER, DIMENSION(4, MAXCNT) :: report
   EXTERNAL q2edit, q2init, q2seti, wdbsar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Saves the 3 arrays of attributes in attributes index(1, 2, and 3)
   !     for each of the data sets in dsn.  An error message is written
   !     to file unit OT for each attribute that was not successfully
   !     added to a data set.  If sclu > 0, an error message is written to
   !     the screen for the first 100 data sets that had problems.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - >0 - message file cluster
   !              =0 - no screen io
   !     SGRP   - message file cluster number
   !     WDMSFL - Fortran unit number of wdm file
   !     OT     - Fortran unit number for error messages
   !     CNTDSN - number of data sets
   !     DSN    - array of data sets to save attributes
   !     INDEX  - array of attribute index numbers
   !     ATNAME - array of attribute names
   !     ATTR1  - first attribute
   !     ATTR2  - second attribute
   !     ATTR3  - third attribute
   !     RTCMND - return code
   !               0 - everything successful
   !               1 - user responded Accept to error warning
   !               2 - user responded Prev to error warning
   !              -1 - user responded Oops to error warning

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     RET__  - return code for RETC1 and RETC2
   !                0 - successful
   !              -81 - data set does not exist
   !             -103 - no room on label for attribute
   !             -104 - data present, can't update attribute
   !             -105 - attribute not allowed for this type data set
   !             -109 - incorrect real value for attribute

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA len1, len4/1, 4/

   !     + + + END SPECIFICATIONS + + +

   retcnt = 0
   Rtcmnd = 0
   DO i = 1, Cntdsn
      !       save attributes to data set
      CALL wdbsar(Wdmsfl, Dsn(i), Messfl, Index(1), len1, Attr1(i), retc1)
      IF (retc1/=0) WRITE(Ot, 99001) Dsn(i), Index(1), Atname(1), Attr1(i), retc1
      CALL wdbsar(Wdmsfl, Dsn(i), Messfl, Index(2), len1, Attr2(i), retc2)
      IF (retc2/=0) WRITE(Ot, 99001) Dsn(i), Index(2), Atname(2), Attr2(i), retc2
      CALL wdbsar(Wdmsfl, Dsn(i), Messfl, Index(3), len1, Attr3(i), retc3)
      IF (retc3/=0) WRITE(Ot, 99001) Dsn(i), Index(3), Atname(3), Attr3(i), retc3
      IF (retcnt < MAXCNT .AND. (retc1/=0 .OR. retc2/=0 .OR. retc3/=0)) THEN
         !         problem putting attributes on wdm
         retcnt = retcnt + 1
         report(1, retcnt) = Dsn(i)
         report(2, retcnt) = retc1
         report(3, retcnt) = retc2
         report(4, retcnt) = retc3
      END IF
   END DO

   IF (retcnt >= 1 .AND. Sclu > 0) THEN
      !       problem with attributes, warn user
      CALL q2init(Messfl, Sclu, Sgrp)
      CALL q2seti(len4, retcnt, report)
      CALL q2edit(retcnt, Rtcmnd)
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(" *** Error writing attribute to wdm file", /, "           dsn =", i10, /, &
         &"         index =", i10, /, "          name =", 4X, a6, /, "         value =", &
         & f10.2, /, "        retcod =", i10)

END SUBROUTINE svatr3


SUBROUTINE svati2(Messfl, Sclu, Sgrp, Wdmsfl, Ot, Cntdsn, Dsn, Index, Atname, Attr1, Attr2, &
      & Rtcmnd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXCNT = 100
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cntdsn
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER :: Wdmsfl
   INTEGER, INTENT(IN) :: Ot
   INTEGER, DIMENSION(Cntdsn) :: Dsn
   INTEGER, DIMENSION(2) :: Index
   CHARACTER(6), INTENT(IN), DIMENSION(2) :: Atname
   INTEGER, DIMENSION(Cntdsn) :: Attr1
   INTEGER, DIMENSION(Cntdsn) :: Attr2
   INTEGER :: Rtcmnd
   !
   ! Local variable declarations
   !
   INTEGER :: i, retc1, retc2, retcnt
   INTEGER, SAVE :: len1, len3
   INTEGER, DIMENSION(3, MAXCNT) :: report
   EXTERNAL q2edit, q2init, q2seti, wdbsai
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Saves the 4 arrays of attributes in attributes index(1), index(2),
   !     index(3), and index(4) for each of the data sets in dsn.  An error
   !     message is written to file unit OT for each attribute that was
   !     not successfully added to a data set.If sclu > 0, an error message
   !     is written to the screen for the first 100 data sets that had
   !     problems.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - >0 - message file cluster
   !              =0 - no screen io
   !     SGRP   - message file cluster number
   !     WDMSFL - Fortran unit number of wdm file
   !     OT     - Fortran unit number for error messages
   !     CNTDSN - number of data sets
   !     DSN    - array of data sets to save attributes
   !     INDEX  - array of attribute index numbers
   !     ATNAME - array of attribute names
   !     ATTR1  - first attribute
   !     ATTR2  - second attribute
   !     RTCMND - return code
   !               0 - everything successful
   !               1 - user responded Accept to error warning
   !               2 - user responded Prev to error warning
   !              -1 - user responded Oops to error warning

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     RETC_  - return code for RETC1, RETC2, RETC3, and RETC4
   !                0 - successful
   !              -81 - data set does not exist
   !             -103 - no room on label for attribute
   !             -104 - data present, can't update attribute
   !             -105 - attribute not allowed for this type data set
   !             -109 - incorrect real value for attribute

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA len1, len3/1, 3/

   !     + + + END SPECIFICATIONS + + +

   retcnt = 0
   Rtcmnd = 0
   DO i = 1, Cntdsn
      !       save attributes to data set
      CALL wdbsai(Wdmsfl, Dsn(i), Messfl, Index(1), len1, Attr1(i), retc1)
      IF (retc1/=0) WRITE(Ot, 99001) Dsn(i), Index(1), Atname(1), Attr1(i), retc1
      CALL wdbsai(Wdmsfl, Dsn(i), Messfl, Index(2), len1, Attr2(i), retc2)
      IF (retc2/=0) WRITE(Ot, 99001) Dsn(i), Index(2), Atname(2), Attr2(i), retc2
      IF (retcnt < MAXCNT .AND. (retc1/=0 .OR. retc2/=0)) THEN
         !         problem putting attributes on wdm
         retcnt = retcnt + 1
         report(1, retcnt) = Dsn(i)
         report(2, retcnt) = retc1
         report(3, retcnt) = retc2
      END IF
   END DO

   IF (retcnt >= 1 .AND. Sclu > 0) THEN
      !       problem with attributes, warn user
      CALL q2init(Messfl, Sclu, Sgrp)
      CALL q2seti(len3, retcnt, report)
      CALL q2edit(retcnt, Rtcmnd)
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(" *** Error writing attribute to wdm file", /, "           dsn =", i10, /, &
         &"         index =", i10, /, "          name =", 4X, a6, /, "         value =", i10, &
         & /, "        retcod =", i10)

END SUBROUTINE svati2


SUBROUTINE svati4(Messfl, Sclu, Sgrp, Wdmsfl, Ot, Cntdsn, Dsn, Index, Atname, Attr1, Attr2, Attr3, &
      & Attr4, Rtcmnd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXCNT = 100
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cntdsn
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER :: Wdmsfl
   INTEGER, INTENT(IN) :: Ot
   INTEGER, DIMENSION(Cntdsn) :: Dsn
   INTEGER, DIMENSION(4) :: Index
   CHARACTER(6), INTENT(IN), DIMENSION(4) :: Atname
   INTEGER, DIMENSION(Cntdsn) :: Attr1
   INTEGER, DIMENSION(Cntdsn) :: Attr2
   INTEGER, DIMENSION(Cntdsn) :: Attr3
   INTEGER, DIMENSION(Cntdsn) :: Attr4
   INTEGER :: Rtcmnd
   !
   ! Local variable declarations
   !
   INTEGER :: i, retc1, retc2, retc3, retc4, retcnt
   INTEGER, SAVE :: len1, len5
   INTEGER, DIMENSION(5, MAXCNT) :: report
   EXTERNAL q2edit, q2init, q2seti, wdbsai
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Saves the 4 arrays of attributes in attributes index(1), index(2),
   !     index(3), and index(4) for each of the data sets in dsn.  An error
   !     message is written to file unit OT for each attribute that was
   !     not successfully added to a data set.  If sclu > 0, an error message
   !     is written to the screen for the first 100 data sets that had
   !     problems.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - >0 - message file cluster
   !              =0 - no screen io
   !     SGRP   - message file cluster number
   !     WDMSFL - Fortran unit number of wdm file
   !     OT     - Fortran unit number for error messages
   !     CNTDSN - number of data sets
   !     DSN    - array of data sets to save attributes
   !     INDEX  - array of attribute index numbers
   !     ATNAME - array of attribute names
   !     ATTR1  - first attribute
   !     ATTR2  - second attribute
   !     ATTR3  - third attribute
   !     ATTR4  - fourth attribute
   !     RTCMND - return code
   !               0 - everything successful
   !               1 - user responded Accept to error warning
   !               2 - user responded Prev to error warning
   !              -1 - user responded Oops to error warning

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     RETC_  - return code for RETC1, RETC2, RETC3, and RETC4
   !                0 - successful
   !              -81 - data set does not exist
   !             -103 - no room on label for attribute
   !             -104 - data present, can't update attribute
   !             -105 - attribute not allowed for this type data set
   !             -109 - incorrect real value for attribute

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA len1, len5/1, 5/

   !     + + + END SPECIFICATIONS + + +

   retcnt = 0
   Rtcmnd = 0
   DO i = 1, Cntdsn
      !       save attributes to data set
      CALL wdbsai(Wdmsfl, Dsn(i), Messfl, Index(1), len1, Attr1(i), retc1)
      IF (retc1/=0) WRITE(Ot, 99001) Dsn(i), Index(1), Atname(1), Attr1(i), retc1
      CALL wdbsai(Wdmsfl, Dsn(i), Messfl, Index(2), len1, Attr2(i), retc2)
      IF (retc2/=0) WRITE(Ot, 99001) Dsn(i), Index(2), Atname(2), Attr2(i), retc2
      CALL wdbsai(Wdmsfl, Dsn(i), Messfl, Index(3), len1, Attr3(i), retc3)
      IF (retc3/=0) WRITE(Ot, 99001) Dsn(i), Index(3), Atname(3), Attr3(i), retc3
      CALL wdbsai(Wdmsfl, Dsn(i), Messfl, Index(4), len1, Attr4(i), retc4)
      IF (retc4/=0) WRITE(Ot, 99001) Dsn(i), Index(4), Atname(4), Attr4(i), retc4
      IF (retcnt < MAXCNT .AND. (retc1/=0 .OR. retc2/=0 .OR. retc3/=0 .OR. retc4/=0)) THEN
         !         problem putting attributes on wdm
         retcnt = retcnt + 1
         report(1, retcnt) = Dsn(i)
         report(2, retcnt) = retc1
         report(3, retcnt) = retc2
         report(4, retcnt) = retc3
         report(5, retcnt) = retc4
      END IF
   END DO

   IF (retcnt >= 1 .AND. Sclu > 0) THEN
      !       problem with attributes, warn user
      CALL q2init(Messfl, Sclu, Sgrp)
      CALL q2seti(len5, retcnt, report)
      CALL q2edit(retcnt, Rtcmnd)
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(" *** Error writing attribute to wdm file", /, "           dsn =", i10, /, &
         &"         index =", i10, /, "          name =", 4X, a6, /, "         value =", i10, &
         & /, "        retcod =", i10)

END SUBROUTINE svati4


SUBROUTINE svatc1(Messfl, Sclu, Sgrp, Wdmsfl, Ot, Cntdsn, Dsn, Index, Atname, Attr1, Lena, Rtcmnd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXCNT = 100
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cntdsn
   INTEGER :: Lena
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER :: Wdmsfl
   INTEGER, INTENT(IN) :: Ot
   INTEGER, DIMENSION(Cntdsn) :: Dsn
   INTEGER :: Index
   CHARACTER(6), INTENT(IN) :: Atname
   CHARACTER(1), DIMENSION(Lena, Cntdsn) :: Attr1
   INTEGER :: Rtcmnd
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, retc1, retcnt
   INTEGER, SAVE :: len1, len2
   INTEGER, DIMENSION(2, MAXCNT) :: report
   EXTERNAL q2edit, q2init, q2seti, wdbsac
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Saves the array of attributes in attribute attr for each of
   !     the data sets in dsn.  An error message is written to file
   !     unit OT for each attribute that was not successfully added
   !     to a data set.  If sclu > 0, an error message is written to
   !     the screen for the first 100 data sets that had problems.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - >0 - message file cluster
   !              =0 - no screen io
   !     SGRP   - message file cluster number
   !     WDMSFL - Fortran unit number of wdm file
   !     OT     - Fortran unit number for error messages
   !     CNTDSN - number of data sets
   !     DSN    - array of data sets to save attribute
   !     INDEX  - index number of attribute
   !     ATNAME - name of attribute
   !     ATTR1  - attribute
   !     LENA   - length of attribute
   !     RTCMND - return code
   !               0 - everything successful
   !               1 - user responded Accept to error warning
   !               2 - user responded Prev to error warning
   !              -1 - user responded Oops to error warning

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     RETC1  - return code
   !                0 - successful
   !              -81 - data set does not exist
   !             -103 - no room on label for attribute
   !             -104 - data present, can't update attribute
   !             -105 - attribute not allowed for this type data set
   !             -109 - incorrect real value for attribute

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA len1, len2/1, 2/

   !     + + + END SPECIFICATIONS + + +

   retcnt = 0
   Rtcmnd = 0
   DO i = 1, Cntdsn
      !       save attribute to data set
      CALL wdbsac(Wdmsfl, Dsn(i), Messfl, Index, Lena, Attr1(1, i), retc1)
      IF (retc1/=0) THEN
         !         problem putting attributes on wdm
         WRITE(Ot, 99001) Dsn(i), Index, Atname

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(" *** Error writing attribute to wdm file", /, "           dsn =", i10, /, &
               &"         index =", i10, /, "          name =", 4X, a6)
         WRITE(Ot, 99002)(Attr1(j, i), j = 1, Lena)
         99002 FORMAT("         value =", 48A)
         WRITE(Ot, 99003) retc1
         99003 FORMAT("        retcod =", i10)
         IF (retcnt < MAXCNT) THEN
            retcnt = retcnt + 1
            report(1, retcnt) = Dsn(i)
            report(2, retcnt) = retc1
         END IF
      END IF
   END DO

   IF (retcnt >= 1 .AND. Sclu > 0) THEN
      !       problem with attributes, warn user
      CALL q2init(Messfl, Sclu, Sgrp)
      CALL q2seti(len2, retcnt, report)
      CALL q2edit(retcnt, Rtcmnd)
   END IF

END SUBROUTINE svatc1


SUBROUTINE svatrm(Messfl, Sclu, Sgrp, Wdmsfl, Ot, Cntatr, Dsn, Index, Atname, Attrm, Rtcmnd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXCNT = 100
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cntatr
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER :: Wdmsfl
   INTEGER, INTENT(IN) :: Ot
   INTEGER :: Dsn
   INTEGER, DIMENSION(Cntatr) :: Index
   CHARACTER(6), INTENT(IN), DIMENSION(Cntatr) :: Atname
   REAL, DIMENSION(Cntatr) :: Attrm
   INTEGER :: Rtcmnd
   !
   ! Local variable declarations
   !
   INTEGER :: i, retc, retcnt
   INTEGER, SAVE :: ind1, len1, len2, len4, len6
   CHARACTER(6), DIMENSION(MAXCNT) :: repatn
   INTEGER, DIMENSION(2, MAXCNT) :: report
   EXTERNAL q2edit, q2init, q2sctf, q2seti, wdbsar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     For dsn, saves the array attrm of attributes in attributes index.
   !     An errir nessage is written to file unit OT for each attribute
   !     that was not successfully added to a data set.  An error message
   !     is written to the screen for the first 100 data sets that had
   !     problems.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - message file group number
   !     SGRP   - message file cluster number
   !     WDMSFL - Fortran unit number of wdm file
   !     OT     - Fortran unit number for error messages
   !     CNTDSN - number of attributes to be saved
   !     DSN    - data set to save attributes in
   !     INDEX  - array of attribute index numbers
   !     ATNAME - array of attribute names
   !     ATTRM  - array of attribute values
   !     RTCMND - return code
   !               0 - everything successful
   !               1 - user responded Accept to error warning
   !               2 - user responded Prev to error warning
   !              -1 - user responded Oops to error warning

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     RETC   - return code for RETC1 and RETC2
   !                0 - successful
   !              -81 - data set does not exist
   !             -103 - no room on label for attribute
   !             -104 - data present, can't update attribute
   !             -105 - attribute not allowed for this type data set
   !             -109 - incorrect real value for attribute

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA len1, len2, len4, len6, ind1/1, 2, 4, 6, 1/

   !     + + + END SPECIFICATIONS + + +

   retcnt = 0
   Rtcmnd = 0
   DO i = 1, Cntatr
      !       save attributes to data set
      CALL wdbsar(Wdmsfl, Dsn, Messfl, Index(i), len1, Attrm(i), retc)
      IF (retc/=0) THEN
         !         problem saving attribute value
         WRITE(Ot, 99001) Dsn, Index(i), Atname(i), Attrm(i), retc

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(" *** Error writing attribute to wdm file", /, "           dsn =", i10, /, &
               &"         index =", i10, /, "          name =", 4X, a6, /, "         value =", &
               & f10.2, /, "        retcod =", i10)
         IF (retcnt < MAXCNT) THEN
            !           save info for screen message
            retcnt = retcnt + 1
            report(1, retcnt) = Dsn
            report(2, retcnt) = retc
            repatn(retcnt) = Atname(i)
         END IF
      END IF
   END DO

   IF (retcnt >= 1 .AND. Sclu > 0) THEN
      !       problem with attributes, warn user
      CALL q2init(Messfl, Sclu, Sgrp)
      CALL q2seti(len2, retcnt, report)
      CALL q2sctf(ind1, len6, retcnt, repatn)
      CALL q2edit(retcnt, Rtcmnd)
   END IF

END SUBROUTINE svatrm
