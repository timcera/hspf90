!     ---------------------------------------

!     DSS Time-Series Buffer Common Block
integer, parameter :: klbuff = 2400, nibuff = 100

integer(KIND=INT32) :: ilbuff(klbuff), intbuf(nibuff)

real :: buff(klbuff)

equivalence(ilbuff, buff)
common/zdssts/buff, intbuf

!     ---------------------------------------
