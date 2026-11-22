set(SRCS HSPSTA.F90)

abspath("${SRCS}" NSRCS)

set(NEWAQT_SRCS
    "${NSRCS}"
    PARENT_SCOPE)
