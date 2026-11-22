set(SRCS QTDATE.F90)

abspath("${SRCS}" NSRCS)

set(WAIDE_SRCS
    "${NSRCS}"
    PARENT_SCOPE)
