!     include file CSPINS.INC - common block to store special action
!     instructions

!     + + + HISTORY + + +
!     12/16/2004 - jlk&pbd - added new variables for changing
!        MFACT during execution

COMMON/cspins/spwsiv, spins, spptr, spumin, spumpo, spumpt, nspum, nspunm, spoutm

INTEGER :: spwsiv, spins(lenspi, mxspin), spptr(mxspin), &
           spumin(26, mxspum), spumpo(mxspum), spumpt, nspum, nspunm, spoutm

EQUIVALENCE(spins, spinsr), (spumin, spumir)
REAL :: spinsr(lenspi, mxspin), spumir(26, mxspum)

!     SPWSIV - Last interval for which workspace has been updated
!     SPINS  - Special Action instructions
!              SPINS(1,*)  - YR      - Year
!              SPINS(2,*)  - MON     - Month
!              SPINS(3,*)  - DAY     - Day
!              SPINS(4,*)  - HR      - Hour
!              SPINS(5,*)  - MIN     - Minute
!              SPINS(6,*)  - TYPCOD  - Type code: 2=Integer, 3=Real,
!                                      4=Double Precision
!              SPINS(7,*)  - ADDR    - >0: Address in OSV
!                                      <0: ABS is Workspace address
!              SPINS(8,*)  - ACTCOD  -  1:    =   2:   +=   3:   -=
!                                       4:   *=   5:   /=   6:  MIN
!                                       7:  MAX   8:  ABS   9:  INT
!                                      10:   ^=  11:   LN  12:  LOG
!                                      13:  MOD  14: MOVT  15: MOV1
!                                      16: MOV2
!              SPINS(9,*)  - IVAL     - Integer version of Action value
!              SPINSR(9,*) - RVAL     - Real version of Action value
!              SPINS(10,*) - VNAME(1) - Name of target variable (first 4 chars)
!              SPINS(11,*) - VNAME(2) -            "            (last 2 chars)
!              SPINS(12,*) - VSUB(1)  - Subscripts of target variable
!              SPINS(13,*) - VSUB(2)  -            "
!              SPINS(14,*) - VSUB(3)  -            "
!                  or      - TARUVQ   - Index of target Workspace UVQUAN
!              SPINS(15,*) - DSIND    - Index of distribution
!              SPINS(16,*) - DSPOS    - Current position within distribution
!              SPINS(17,*) - DEFFRC   - Current deferred fraction from
!                                       distribution
!              SPINS(18,*) - LOGBLK   - Logical block containing Action
!              SPINS(19,*) - ACTUVQ   - Index of UVQUAN holding action value
!              SPINS(20,*) - ALLDEL   - >0: minutes to advance date for undated
!                                           (=delt)
!                                       =0: date is not updated
!                                       <0: minutes to advance date for deferred
!              SPINS(21,*) - ACCADD   - Address of variable accumulator.
!              SPINS(22,*) - UCIPOS   - UCI order (after expansion of repeats
!                                       and multiple UVNAMEs)
!              SPINS(23,*) - HDRPTR   - pointer to first header line in buffer
!              SPINS(24,*) - HDRNUM   - number of header lines in buffer
!              SPINS(25,*) - FTRPTR   - pointer to first footer line in buffer
!              SPINS(26,*) - FTRNUM   - number of footer lines in buffer
!     SPPTR  - Sort pointers for Special Action instructions
!     SPUMIN - Special Actions update mfact instructions (SPUMIR-real version)
!              SPUMIN(1,*) - source volume name
!              SPUMIN(3,*) - source volume number
!              SPUMIN(4,*) - source group name
!              SPUMIN(6,*) - source member name
!              SPUMIN(8,*) - source member subscripts
!              SPUMIR(10,*) - new mfact
!              SPUMIN(11,*) - update function
!              SPUMIN(12,*) - target volume name
!              SPUMIN(14,*) - target volume number
!              SPUMIN(15,*) - target group name
!              SPUMIN(17,*) - target member name
!              SPUMIN(19,*) - target member subscripts
!              SPUMIN(21,*)  - Year
!              SPUMIN(22,*)  - Month
!              SPUMIN(23,*)  - Day
!              SPUMIN(24,*)  - Hour
!              SPUMIN(25,*)  - Minute
!              SPUMIN(26,*)  - Index of UVQUAN holding mfact
!     SPUMPO - Sort by date position for recs in SPUMIN
!     SPUMPT - Sort pointer for mfact update instructions
!     NSPUM  - Number of special actions update mfact instructions
!     NSPUNM - Number of undated special actions update mfact instructions
!     SPOUTM - Special action output level for MFACT changes

COMMON/cspch/sphdr, spftr

CHARACTER(LEN=80) :: sphdr(mxsphf)
CHARACTER(LEN=20) :: spftr(mxsphf)
