!     ---------------------------------------

!     Internal record buffers
integer, parameter :: mxbuff = 6

common/zdssbz/ibuff, jcrec, jbunit, jwrite, lsbuff, lockbf, jbuff, jmxrec

integer(KIND=INT32) :: ibuff(nbsize + 1, mxbuff), jcrec(mxbuff), jbunit(mxbuff), &
                       jwrite(mxbuff), jbuff, jmxrec(mxbuff)

logical :: lsbuff(mxbuff), lockbf(mxbuff)

!     ---------------------------------------
