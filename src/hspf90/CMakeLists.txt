include_directories(${CMAKE_SOURCE_DIR}/src/include)
include_directories(${CMAKE_SOURCE_DIR}/src/hspf90)

add_subdirectory(lib/hec)
add_subdirectory(lib/hspf90)
add_subdirectory(bin)
