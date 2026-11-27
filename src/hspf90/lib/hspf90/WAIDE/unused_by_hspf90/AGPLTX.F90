!

SUBROUTINE optnax(Xtype, Ytype, Alen, Opt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Xtype
   INTEGER, INTENT(IN), DIMENSION(2) :: Ytype
   REAL, INTENT(IN) :: Alen
   INTEGER, INTENT(OUT) :: Opt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Determine combination of axis that is being drawn.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XTYPE  - type of x-axis
   !              0 - time series
   !              >0 - arithmetic, logarithmic, statistical
   !     YTYPE  - type of y-axis: (1) left, (2) right
   !              0 - not included (right only)
   !              1 - airthmetic
   !              2 - logarithmic
   !     ALEN   - length of auxiliary plot axis
   !              > .0001 - auxiliary axis is include
   !              <= .0001 - auxiliary axis is not included
   !     OPT    - axis combination
   !              0 - undefined combination
   !              1 - time plot with left y-axis
   !              2 - time plot with left y-axis and aux axis
   !              3 - time plot with left and right y-axis and aux axis
   !              4 - time plot with left and right y-axis
   !              5 - x-y plot with left y-axis
   !              6 - x-y plot with left and right y-axis

   !     + + + END SPECIFICATIONS + + +

   !     initialize axis option to unknown
   Opt = 0

   !     determine axis option
   IF (Xtype == 0) THEN
      !       time series plot so there is no x-axis title
      IF (Alen > 0.0001) THEN
         !         auxilary axis included
         IF (Ytype(2) == 0) THEN
            !           no right axis
            Opt = 2
         ELSE
            !           include right axis
            Opt = 3
         END IF
      ELSE IF (Ytype(2) == 0) THEN
         !         no right axis and no auxilary axis
         Opt = 1
      ELSE
         !         include right axis, no auxilary axis
         Opt = 4
      END IF
      !       x-y plot, no auxilary axis
   ELSE IF (Ytype(2) == 0) THEN
      !         no right axis
      Opt = 5
   ELSE
      !         include right axis
      Opt = 6
   END IF

END SUBROUTINE optnax


SUBROUTINE pltiti(Loc, Row, Long, Ltxt, Text, Buffer)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ltxt
   INTEGER, INTENT(IN) :: Loc
   INTEGER, INTENT(IN) :: Row
   INTEGER, INTENT(IN) :: Long
   CHARACTER(1), DIMENSION(Ltxt) :: Text
   CHARACTER(1), DIMENSION(468) :: Buffer
   !
   ! Local variable declarations
   !
   INTEGER :: add, len, lfnd, n, posb, post
   INTEGER, SAVE :: l1
   CHARACTER(1), SAVE :: nxtlin
   INTEGER, EXTERNAL :: strfnd
   EXTERNAL chrchr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Moves axes titles into the appropriate location in the titles
   !     buffer.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LOC    - starting location in the titles array for the text
   !     ROW    - number of "rows" in title text, each of length long
   !     LONG   - length of each "row" in text
   !     LTXT   - total length of title text
   !     TEXT   - plot or axis title
   !     BUFFER - buffer for plot and axis titles

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA nxtlin, l1/"&", 1/

   !     + + + END SPECIFICATIONS + + +

   lfnd = Long + 1
   posb = Loc
   post = 1
   DO n = 1, Row
      len = strfnd(lfnd, Text(post), l1, nxtlin)
      IF (len <= 0) THEN
         !         next line character not found, save all in this row
         add = Long
         len = Long
         CALL chrchr(len, Text(post), Buffer(posb))
      ELSE IF (len == 1) THEN
         !         next line character in first position, blank line?
         add = 1
         Buffer(posb) = " "
      ELSE
         !         found next line character in text, save til next line
         add = len
         len = len - 1
         CALL chrchr(len, Text(post), Buffer(posb))
      END IF
      posb = posb + Long
      post = post + add
   END DO

END SUBROUTINE pltiti


SUBROUTINE pltito(Loc, Row, Long, Ltxt, Buffer, Text)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ltxt
   INTEGER, INTENT(IN) :: Loc
   INTEGER, INTENT(IN) :: Row
   INTEGER :: Long
   CHARACTER(1), DIMENSION(468) :: Buffer
   CHARACTER(1), DIMENSION(Ltxt) :: Text
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: cknblk
   INTEGER :: n, posb, post
   CHARACTER(1), SAVE :: nxtlin
   EXTERNAL chrchr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Moves the axes title from the titles buffer in to text.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LOC    - starting location in the titles array for the text
   !     ROW    - number of "rows" in title text, each of length long
   !     LONG   - length of each "row" in text
   !     LTXT   - total length of title text

   !     BUFFER - buffer for plot and axis titles
   !     TEXT   - plot or axis title

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA nxtlin/"&"/

   !     + + + END SPECIFICATIONS + + +

   posb = Loc
   post = 1
   DO n = 1, Row
      CALL chrchr(Long, Buffer(posb), Text(post))
      !         text is not empty, insert next line delimeter
      IF (n > 1 .AND. cknblk(Long, Text(post)) == 1) Text(post - 1) = nxtlin
      posb = posb + Long
      post = post + Long + 1
   END DO
   !       plot title has line delimeter at the end
   IF (post == 237) Text(post) = nxtlin

END SUBROUTINE pltito


SUBROUTINE plscli(Type, Ipt, Rpts, Rpta, Imin, Imax, Idef, Rmin, Rmax, Rdef)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Type
   INTEGER, INTENT(IN) :: Ipt
   INTEGER, INTENT(IN) :: Rpts
   INTEGER, INTENT(IN) :: Rpta
   INTEGER, INTENT(OUT), DIMENSION(*) :: Imin
   INTEGER, INTENT(OUT), DIMENSION(*) :: Imax
   INTEGER, INTENT(OUT), DIMENSION(*) :: Idef
   REAL, INTENT(OUT), DIMENSION(*) :: Rmin
   REAL, INTENT(OUT), DIMENSION(*) :: Rmax
   REAL, INTENT(OUT), DIMENSION(*) :: Rdef
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(3), SAVE :: idf, imn, imx
   INTEGER :: indx
   REAL, DIMENSION(3, 2), SAVE :: rdf, rmn, rmx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Sets the minimum, maximum and default values for the fields
   !     number of tics, min and max scale values, min and max values
   !     of the data for the scale screen.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TYPE   - type of scale
   !              1 - arithetic
   !              2 - logarithmic
   !              3 - probability
   !     IPT    - array position for tic marks
   !     RPTS   - array position for min and max scale values
   !     RPTA   - array position for actual data limits
   !     IMIN   - minimum number of tic marks
   !     IMAX   - maximum number of tic marks
   !     IDEF   - default number of tic marks
   !     RMIN   - minimum value for scale and of data
   !     RMAX   - maximum value for scale and of data
   !     RDEF   - default value for scale and of data

   !     + + + LOCAL VARIABLES + + +

   !     + + + DATA INITIALIZATIONS + + +
   !                 arith   log    prob  arith   log    prob
   DATA imn/1, 0, 0/
   DATA imx/20, 0, 0/
   DATA idf/10, 0, 0/
   DATA rmn/ -999.0, -1.0E9, -9.0, -999.0, -1.0E9, -9.0/
   DATA rmx/ -999.0, 1.0E9, 9.0, -999.0, 1.0E9, 9.0/
   DATA rdf/0.0, 0.01, 2.0, 1.0, 100.0, 2.0/

   !     + + + END SPECIFICATIONS + + +

   indx = Type
   IF (indx < 1) indx = 1
   IF (indx > 3) indx = 3

   !     set valid range and defaul for tic marks
   Imin(Ipt) = imn(indx)
   Imax(Ipt) = imx(indx)
   Idef(Ipt) = idf(indx)

   !     set valid range and default for min and max scale
   Rmin(Rpts) = rmn(indx, 1)
   Rmax(Rpts) = rmx(indx, 1)
   Rdef(Rpts) = rdf(indx, 1)
   Rmin(Rpts + 1) = rmn(indx, 2)
   Rmax(Rpts + 1) = rmx(indx, 2)
   Rdef(Rpts + 1) = rdf(indx, 2)

   !     set valid range and default for min and max of range of data
   Rmin(Rpta) = rmn(1, 1)
   Rmax(Rpta) = rmx(1, 1)
   Rdef(Rpta) = rdf(1, 1)
   Rmin(Rpta + 1) = rmn(1, 2)
   Rmax(Rpta + 1) = rmn(1, 2)
   Rdef(Rpta + 1) = rdf(1, 2)

END SUBROUTINE plscli


SUBROUTINE scalem(Type, Scle, Nvar, Which, Ymin, Ymax, Plmn, Plmx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nvar
   INTEGER :: Type
   INTEGER, INTENT(IN) :: Scle
   INTEGER, INTENT(IN), DIMENSION(Nvar) :: Which
   REAL, INTENT(IN), DIMENSION(Nvar) :: Ymin
   REAL, INTENT(IN), DIMENSION(Nvar) :: Ymax
   REAL :: Plmn
   REAL :: Plmx
   !
   ! Local variable declarations
   !
   INTEGER :: k
   REAL :: max, min
   EXTERNAL scalit
   !
   ! End of declarations
   !

   !     This routine determines an appropriate scale based on the minimum
   !     and maximum values of curves that will be plotted on the scale.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TYPE   - indicator for type of scale
   !              0 - arithmetic
   !              1 - arithmetic (force 0 for min when min < half max)
   !              2 - logrithmic (untransformed min & max)
   !              3-6 - probability (standard deviates)
   !     SCLE   - indicator for location of scale
   !              1 - left y-axis
   !              2 - right y-axis
   !              3 - auxiliary axis
   !              4 - x-axis
   !     NVAR   - number of variables to be checked
   !     WHICH  - which axis does this variable get plotted against
   !              1 - left y-axis
   !              2 - right y-axis
   !              3 - auxiliary axis
   !              4 - x-axis
   !     YMIN   - minimum value for each variable
   !     YMAX   - maximum value for each variable
   !     PLMN   - neat overall minimum value for SCLE
   !     PLMX   - neat overall maximum value for SCLE

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   min = 1.0E10
   max = 1.0E-10
   DO k = 1, Nvar
      !       check each variable
      IF (Which(k) == Scle) THEN
         !         variable to be plotted on scale being determined
         IF (Ymax(k) > max) max = Ymax(k)
         IF (Ymin(k) < min) min = Ymin(k)
      END IF
   END DO

   !     adjust min and max to neat limits
   CALL scalit(Type, min, max, Plmn, Plmx)

END SUBROUTINE scalem
