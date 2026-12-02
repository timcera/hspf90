include_directories(${CMAKE_SOURCE_DIR}/src/include)
include_directories(${CMAKE_SOURCE_DIR}/src/hspf90)

add_subdirectory(${CMAKE_SOURCE_DIR}/src/include
                 ${CMAKE_CURRENT_BINARY_DIR}/shared_include)
add_subdirectory(lib/hec)
add_subdirectory(lib/hspf90)
add_subdirectory(bin)
