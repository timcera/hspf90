!

SUBROUTINE inwseg(Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     initialize wdm data file unit number for map segments

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - unit number of file containing time series data

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   FIlunt = Wdmsfl

END SUBROUTINE inwseg


SUBROUTINE iniseg(Cura, Numseg, At1, At2, Color1, Color2, Color3, Dnum, Rnum1, Rnum2, Rnum3, &
      & Rnum4, Rnum5)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numseg
   INTEGER, INTENT(IN) :: Cura
   INTEGER, INTENT(IN), DIMENSION(Numseg) :: At1
   INTEGER, INTENT(IN), DIMENSION(Numseg) :: At2
   INTEGER, INTENT(IN), DIMENSION(Numseg) :: Color1
   INTEGER, INTENT(IN), DIMENSION(Numseg) :: Color2
   INTEGER, INTENT(IN), DIMENSION(Numseg) :: Color3
   INTEGER, INTENT(IN), DIMENSION(Numseg) :: Dnum
   REAL, INTENT(IN), DIMENSION(Numseg) :: Rnum1
   REAL, INTENT(IN), DIMENSION(Numseg) :: Rnum2
   REAL, INTENT(IN), DIMENSION(Numseg) :: Rnum3
   REAL, INTENT(IN), DIMENSION(Numseg) :: Rnum4
   REAL, INTENT(IN), DIMENSION(Numseg) :: Rnum5
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     initialize line segments on map

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CURA   - which map animation to initialize
   !     NUMSEG - how many sets to initialize
   !     AT1    - major attribute
   !     AT2    - minor attribute
   !     COLOR1 - first color for this line segment
   !     COLOR2 - second color for this line segment
   !     COLOR3 - third color for this line segment
   !     DNUM   - data set number for this line segment specs
   !     RNUM1  - minimum value for this line segment specs
   !     RNUM2  - maximum value for this line segment specs
   !     RNUM3  - first width of this line segment
   !     RNUM4  - second width of this line segment
   !     RNUM5  - third width of this line segment

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   NSeg(Cura) = Numseg
   DO i = 1, NSeg(Cura)
      ATmaj(Cura, i) = At1(i)
      ATmin(Cura, i) = At2(i)
      CLr1(Cura, i) = Color1(i)
      CLr2(Cura, i) = Color2(i)
      CLr3(Cura, i) = Color3(i)
      DSn(Cura, i) = Dnum(i)
      RMin(Cura, i) = Rnum1(i)
      RMax(Cura, i) = Rnum2(i)
      WId1(Cura, i) = Rnum3(i)
      WId2(Cura, i) = Rnum4(i)
      WId3(Cura, i) = Rnum5(i)
   END DO

END SUBROUTINE iniseg


SUBROUTINE modseg(Cura, I, At1, At2, Color1, Color2, Color3, Min, Max, Dset, Width1, Width2, &
      & Width3)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cura
   INTEGER, INTENT(IN) :: I
   INTEGER, INTENT(IN) :: At1
   INTEGER, INTENT(IN) :: At2
   INTEGER, INTENT(IN) :: Color1
   INTEGER, INTENT(IN) :: Color2
   INTEGER, INTENT(IN) :: Color3
   REAL, INTENT(IN) :: Min
   REAL, INTENT(IN) :: Max
   INTEGER, INTENT(IN) :: Dset
   REAL, INTENT(IN) :: Width1
   REAL, INTENT(IN) :: Width2
   REAL, INTENT(IN) :: Width3
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     modify line segment specs

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CURA   - which animation
   !     I      - which set of specs to modify
   !     AT1    - major attribute
   !     AT2    - minor attribute
   !     COLOR1 - first color for this line segment
   !     COLOR2 - second color for this line segment
   !     COLOR3 - third color for this line segment
   !     DSET   - data set number for this line segment specs
   !     MIN    - minimum value for this line segment specs
   !     MAX    - maximum value for this line segment specs
   !     WIDTH1 - first width of line segment
   !     WIDTH2 - second width of line segment
   !     WIDTH3 - third width of line segment

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   ATmaj(Cura, I) = At1
   ATmin(Cura, I) = At2
   CLr1(Cura, I) = Color1
   CLr2(Cura, I) = Color2
   CLr3(Cura, I) = Color3
   DSn(Cura, I) = Dset
   RMin(Cura, I) = Min
   RMax(Cura, I) = Max
   WId1(Cura, I) = Width1
   WId2(Cura, I) = Width2
   WId3(Cura, I) = Width3

END SUBROUTINE modseg


SUBROUTINE getseg(Cura, I, At1, At2, Color1, Color2, Color3, Min, Max, Dset, Width1, Width2, &
      & Width3)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cura
   INTEGER, INTENT(IN) :: I
   INTEGER, INTENT(OUT) :: At1
   INTEGER, INTENT(OUT) :: At2
   INTEGER, INTENT(OUT) :: Color1
   INTEGER, INTENT(OUT) :: Color2
   INTEGER, INTENT(OUT) :: Color3
   REAL, INTENT(OUT) :: Min
   REAL, INTENT(OUT) :: Max
   INTEGER, INTENT(OUT) :: Dset
   REAL, INTENT(OUT) :: Width1
   REAL, INTENT(OUT) :: Width2
   REAL, INTENT(OUT) :: Width3
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get specs for a line segment to be drawn on map

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CURA   - which animation
   !     I      - which set of specs to get
   !     AT1    - major attribute
   !     AT2    - minor attribute
   !     COLOR1 - first color for this line segment
   !     COLOR2 - second color for this line segment
   !     COLOR3 - third color for this line segment
   !     DSET   - data set number for this line segment specs
   !     MIN    - minimum value for this line segment specs
   !     MAX    - maximum value for this line segment specs
   !     WIDTH1 - first width of line segment
   !     WIDTH2 - second width of line segment
   !     WIDTH3 - third width of line segment

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   At1 = ATmaj(Cura, I)
   At2 = ATmin(Cura, I)
   Color1 = CLr1(Cura, I)
   Color2 = CLr2(Cura, I)
   Color3 = CLr3(Cura, I)
   Dset = DSn(Cura, I)
   Min = RMin(Cura, I)
   Max = RMax(Cura, I)
   Width1 = WId1(Cura, I)
   Width2 = WId2(Cura, I)
   Width3 = WId3(Cura, I)

END SUBROUTINE getseg


SUBROUTINE gtnseg(Cura, Numseg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cura
   INTEGER, INTENT(OUT) :: Numseg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get number of specs for a line segments

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CURA   - animation number
   !     NUMSEG - number of line segment specs

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Numseg = NSeg(Cura)

END SUBROUTINE gtnseg


SUBROUTINE copseg(Cura, Segbid, Segid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cura
   INTEGER, INTENT(IN) :: Segbid
   INTEGER, INTENT(INOUT) :: Segid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a new line specs set

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CURA   - which animation
   !     SEGBID - spec set base id - default values for new spec set
   !     SEGID  - identifier of new specs

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Segid = NSeg(Cura) + 1
   IF (Segid <= MXSEG) THEN
      !       room for a new set
      IF (Segbid > 0 .AND. Segbid <= NSeg(Cura)) THEN
         !         use base for set defaults
         ATmaj(Cura, Segid) = ATmaj(Cura, Segbid)
         ATmin(Cura, Segid) = ATmin(Cura, Segbid)
         CLr1(Cura, Segid) = CLr1(Cura, Segbid)
         CLr2(Cura, Segid) = CLr2(Cura, Segbid)
         CLr3(Cura, Segid) = CLr3(Cura, Segbid)
         DSn(Cura, Segid) = DSn(Cura, Segbid)
         RMin(Cura, Segid) = RMin(Cura, Segbid)
         RMax(Cura, Segid) = RMax(Cura, Segbid)
         WId1(Cura, Segid) = WId1(Cura, Segbid)
         WId2(Cura, Segid) = WId2(Cura, Segbid)
         WId3(Cura, Segid) = WId3(Cura, Segbid)
      ELSE
         !         general defaults
         ATmaj(Cura, Segid) = 0
         ATmin(Cura, Segid) = 0
         CLr1(Cura, Segid) = 0
         CLr2(Cura, Segid) = 0
         CLr3(Cura, Segid) = 0
         DSn(Cura, Segid) = 0
         RMin(Cura, Segid) = 0.0
         RMax(Cura, Segid) = 0.0
         WId1(Cura, Segid) = 1.0
         WId2(Cura, Segid) = 1.0
         WId3(Cura, Segid) = 1.0
      END IF
      !       update number
      NSeg(Cura) = Segid
   ELSE
      !       no room
      Segid = 0
   END IF

END SUBROUTINE copseg


SUBROUTINE delseg(Cura, Segdid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cura
   INTEGER, INTENT(IN) :: Segdid
   !
   ! Local variable declarations
   !
   INTEGER :: id
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete a line spec set

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CURA   - current animation
   !     SEGDID - spec set id to delete

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Segdid > 0 .AND. Segdid <= NSeg(Cura)) THEN
      !       the set exists to delete
      IF (Segdid < NSeg(Cura)) THEN
         !         move later sets
         DO id = Segdid, NSeg(Cura) - 1
            ATmaj(Cura, id) = ATmaj(Cura, id + 1)
            ATmin(Cura, id) = ATmin(Cura, id + 1)
            CLr1(Cura, id) = CLr1(Cura, id + 1)
            CLr2(Cura, id) = CLr2(Cura, id + 1)
            CLr3(Cura, id) = CLr3(Cura, id + 1)
            DSn(Cura, id) = DSn(Cura, id + 1)
            RMin(Cura, id) = RMin(Cura, id + 1)
            RMax(Cura, id) = RMax(Cura, id + 1)
            WId1(Cura, id) = WId1(Cura, id + 1)
            WId2(Cura, id) = WId2(Cura, id + 1)
            WId3(Cura, id) = WId3(Cura, id + 1)
         END DO
      END IF
      !       update number of sets
      NSeg(Cura) = NSeg(Cura) - 1
   END IF

END SUBROUTINE delseg


SUBROUTINE stnani(Numani)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numani
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set number of animations

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NUMANI - number of animations

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Numani > MXANI) THEN
      NAni = MXANI
   ELSE
      NAni = Numani
   END IF

END SUBROUTINE stnani


SUBROUTINE gtnani(Numani)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Numani
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get number of animations

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NUMANI - number of animations

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Numani = NAni

END SUBROUTINE gtnani


SUBROUTINE gtcura(Cani)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Cani
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get current animation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CANI   - current active animation number

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Cani = CUrani

END SUBROUTINE gtcura


SUBROUTINE stcura(Cani)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cani
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set current animation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CANI   - current active animation number

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   CUrani = Cani

END SUBROUTINE stcura


SUBROUTINE getan1(Anim, Name)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Anim
   CHARACTER(20), INTENT(OUT) :: Name
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get name of one animation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ANIM   - number of animation
   !     NAME   - animation name

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Name = ANinam(Anim)

END SUBROUTINE getan1


SUBROUTINE getani(Num, Names)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Num
   CHARACTER(20), INTENT(OUT), DIMENSION(Num) :: Names
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get names of animations

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NUM    - number of names to get
   !     NAMES  - array of animation names

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, Num
      Names(i) = ANinam(i)
   END DO

END SUBROUTINE getani


SUBROUTINE delani(Animid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Animid
   !
   ! Local variable declarations
   !
   INTEGER :: i, id
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete an animation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     ANIMID - animation to delete

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Animid > 0 .AND. Animid <= NAni) THEN
      !       the animation exists to delete
      IF (Animid < NAni) THEN
         !         move later animations
         DO id = Animid, NAni - 1
            DO i = 1, NSeg(id)
               ATmaj(id, i) = ATmaj(id + 1, i)
               ATmin(id, i) = ATmin(id + 1, i)
               CLr1(id, i) = CLr1(id + 1, i)
               CLr2(id, i) = CLr2(id + 1, i)
               CLr3(id, i) = CLr3(id + 1, i)
               DSn(id, i) = DSn(id + 1, i)
               RMin(id, i) = RMin(id + 1, i)
               RMax(id, i) = RMax(id + 1, i)
               WId1(id, i) = WId1(id + 1, i)
               WId2(id, i) = WId2(id + 1, i)
               WId3(id, i) = WId3(id + 1, i)
            END DO
            NSeg(id) = NSeg(id + 1)
            ANinam(id) = ANinam(id + 1)
         END DO
      END IF
      !       update number of animations
      NAni = NAni - 1
   END IF
   !       this animation cannot be current anymore
   IF (CUrani == Animid) CUrani = 0

END SUBROUTINE delani


SUBROUTINE copani(Animid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Animid
   !
   ! Local variable declarations
   !
   INTEGER :: i, newid
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a new animation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     ANIMID - which animation to copy

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   newid = NAni + 1
   IF (newid <= MXANI) THEN
      !       room for a new animation
      DO i = 1, NSeg(Animid)
         ATmaj(newid, i) = ATmaj(Animid, i)
         ATmin(newid, i) = ATmin(Animid, i)
         CLr1(newid, i) = CLr1(Animid, i)
         CLr2(newid, i) = CLr2(Animid, i)
         CLr3(newid, i) = CLr3(Animid, i)
         DSn(newid, i) = DSn(Animid, i)
         RMin(newid, i) = RMin(Animid, i)
         RMax(newid, i) = RMax(Animid, i)
         WId1(newid, i) = WId1(Animid, i)
         WId2(newid, i) = WId2(Animid, i)
         WId3(newid, i) = WId3(Animid, i)
      END DO
      !       update number
      NSeg(newid) = NSeg(Animid)
      ANinam(newid) = "<unnamed animation> "
      NAni = newid
   END IF

END SUBROUTINE copani


SUBROUTINE modani(Id, Name)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Id
   CHARACTER(20), INTENT(IN) :: Name
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     modify a map animation name

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     ID     - animation id
   !     NAME   - animation name

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   !       valid animation
   IF (Id <= MXANI) ANinam(Id) = Name

END SUBROUTINE modani
