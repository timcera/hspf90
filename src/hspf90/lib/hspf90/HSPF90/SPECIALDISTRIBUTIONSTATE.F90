MODULE hspf_special_distribution_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: mxspds = 100
   INTEGER, PUBLIC :: spdcnt(mxspds), spdtst(mxspds), spdtcd(mxspds), spddfg(mxspds)
   REAL, PUBLIC :: spdfrc(10, mxspds)
END MODULE hspf_special_distribution_state
