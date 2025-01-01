
include_directories(${CMAKE_SOURCE_DIR}/src/lib/INCLUDE_ANNE)

add_executable(space SPACE.FOR)
target_link_libraries(space hspf_lib)

install (PROGRAMS ${CMAKE_CURRENT_BINARY_DIR}/space DESTINATION bin)
