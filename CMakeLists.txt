#
# CMakeLists.txt This file is part of HSPF90.
#
# ---------------------------------------------------------------------#
# CMake minimum version                                                #
# ---------------------------------------------------------------------#
cmake_minimum_required(VERSION 3.23)

file(STRINGS "VERSION" HSPF90_VERSION)

project(
  hspf90
  VERSION ${HSPF90_VERSION}
  DESCRIPTION "Hydrologic Simulation Program - Fortran"
  LANGUAGES Fortran
)

# ---------------------------------------------------------------------#
# Build directory check                                                #
# ---------------------------------------------------------------------#
if(${CMAKE_SOURCE_DIR} STREQUAL ${CMAKE_BINARY_DIR})
  message(FATAL_ERROR "Libraries cannot be build in the source directory.")
endif()

enable_language(Fortran)

set(CMAKE_Fortran_FORMAT FREE)

# ---------------------------------------------------------------------#
# Include subdirectories                                               #
# ---------------------------------------------------------------------#

# Add our local modules to the module path
set(CMAKE_MODULE_PATH "${CMAKE_SOURCE_DIR}/cmake/Modules")

include(${CMAKE_MODULE_PATH}/FortranEnvironment.cmake)

# Output a list of compilation commands for source files (useful for on-the-fly
# syntax checking)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

# This INCLUDE statement provides a functions to set up automatic documentation
include(${CMAKE_MODULE_PATH}/MakeFordDocs.cmake)

include(${CMAKE_MODULE_PATH}/abspath.cmake)

# ##############################################################################
# Define the actual files and folders that make up the build
# ##############################################################################

include(GNUInstallDirs)

# Define the name of the unit test binary
set(LIBDIR ${CMAKE_INSTALL_FULL_LIBDIR}/${PROJECT_NAME})
set(INCDIR ${CMAKE_INSTALL_FULL_INCLUDEDIR}/${PROJECT_NAME})

# Add the source for the unit tests
enable_testing()
add_subdirectory(${CMAKE_SOURCE_DIR}/tests)

# Build the documentation
add_subdirectory(docs)

# Export this project for use by others
set(INSTALL_CONFIGDIR ${CMAKE_INSTALL_LIBDIR}/cmake/${PROJECT_NAME})

include(CMakePackageConfigHelpers)
write_basic_package_version_file(
  ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake
  VERSION ${HSPF90_VERSION}
  COMPATIBILITY SameMajorVersion)

configure_package_config_file(
  ${CMAKE_CURRENT_LIST_DIR}/cmake/${PROJECT_NAME}Config.cmake.in
  ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake
  INSTALL_DESTINATION ${INSTALL_CONFIGDIR}
  PATH_VARS INSTALL_CONFIGDIR)

# Install the config and configversion files
install(FILES ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake
              ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake
        DESTINATION ${INSTALL_CONFIGDIR})

# Install the documentation
install(
  DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/docs/
  DESTINATION ${CMAKE_INSTALL_DOCDIR}
  OPTIONAL MESSAGE_NEVER)

set(CONDA_PREFIX "$ENV{CONDA_PREFIX}")

if(CMAKE_INSTALL_PREFIX_INITIALIZED_TO_DEFAULT)
  set_property(CACHE CMAKE_INSTALL_PREFIX PROPERTY VALUE ${CONDA_PREFIX})
endif()

# ---------------------------------------------------------------#
# Compile HSPF90 library                                         #
# ---------------------------------------------------------------#
add_subdirectory(src/hspf90)

# ---------------------------------------------------------------#
# Compile utility programs                                       #
# ---------------------------------------------------------------#
add_subdirectory(src/utils)

# ---------------------------------------------------------------#
# Include message code and create message files                  #
# ---------------------------------------------------------------#
add_subdirectory(src/msg)
