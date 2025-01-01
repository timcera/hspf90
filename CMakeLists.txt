#
# CMakeLists.txt
# This file is part of HSPF.
#
#------------------------------------------------------------------------------------#
#                          CMake minimum version                                     #
#------------------------------------------------------------------------------------#
cmake_minimum_required (VERSION 3.23)

FILE(STRINGS "VERSION" HSPF_VERSION)

PROJECT(HSPF VERSION ${HSPF_VERSION}
  DESCRIPTION "Hydrologic Simulation Program - Fortran"
  LANGUAGES Fortran)

#------------------------------------------------------------------------------------#
#                           Build directory check                                    #
#------------------------------------------------------------------------------------#
if(${CMAKE_SOURCE_DIR} STREQUAL ${CMAKE_BINARY_DIR})
  message(FATAL_ERROR "Libraries cannot be build in the source directory.")
endif(${CMAKE_SOURCE_DIR} STREQUAL ${CMAKE_BINARY_DIR})

enable_language(Fortran)
enable_language(C)

#------------------------------------------------------------------------------------#
#                                Project name                                        #
#------------------------------------------------------------------------------------#
project (hspf Fortran C)

#------------------------------------------------------------------------------------#
#                               Include subdirectories                               #
#------------------------------------------------------------------------------------#

# Add our local modules to the module path
SET(CMAKE_MODULE_PATH "${CMAKE_SOURCE_DIR}/cmake/Modules")

# Output a list of compilation commands for source files
# (useful for on-the-fly syntax checking)
SET(CMAKE_EXPORT_COMPILE_COMMANDS ON)

# All new projects should use Fortran 90 features
IF(NOT CMAKE_Fortran_COMPILER_SUPPORTS_F90)
    MESSAGE(FATAL_ERROR "Fortran compiler does not support F90")
ENDIF(NOT CMAKE_Fortran_COMPILER_SUPPORTS_F90)

# This INCLUDE statement executes code that sets the compile flags for
# DEBUG, RELEASE, and TESTING, stored in the variables
# DEFAULT_Fortran_FLAGS_{DEBUG,RELEASE,TESTING}.  The flags for your
# build type are available in the variable DEFAULT_Fortran_FLAGS.  You
# should review this file and make sure the flags are to your liking.
# DEFAULT_Fortran_FLAGS should be used to set flags for each target
# individually (rather than globally for the whole project).  This
# will allow for better granularity of control over compiler options.
INCLUDE(${CMAKE_MODULE_PATH}/SetFortranFlags.cmake)

# This INCLUDE statement provides a functions to set up automatic
# documentation
INCLUDE(${CMAKE_MODULE_PATH}/MakeFordDocs.cmake)

############################################################
# Define the actual files and folders that make up the build
############################################################

INCLUDE(GNUInstallDirs)

# Define the name of the unit test binary
SET(LIBDIR ${CMAKE_INSTALL_FULL_LIBDIR}/${PROJECT_NAME})
SET(INCDIR ${CMAKE_INSTALL_FULL_INCLUDEDIR}/${PROJECT_NAME})

# Add the source for the unit tests
ENABLE_TESTING()
ADD_SUBDIRECTORY(${CMAKE_SOURCE_DIR}/tests)

# Build the documentation
ADD_FORD_DOCUMENTATION(docs ford-docs.md)

# Export this project for use by others
SET(INSTALL_CONFIGDIR ${CMAKE_INSTALL_LIBDIR}/cmake/${PROJECT_NAME})

INCLUDE(CMakePackageConfigHelpers)
WRITE_BASIC_PACKAGE_VERSION_FILE(
    ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake
    VERSION ${HSPF_VERSION}
    COMPATIBILITY SameMajorVersion
)

CONFIGURE_PACKAGE_CONFIG_FILE(${CMAKE_CURRENT_LIST_DIR}/cmake/${PROJECT_NAME}Config.cmake.in
    ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake
    INSTALL_DESTINATION ${INSTALL_CONFIGDIR}
    PATH_VARS INSTALL_CONFIGDIR
)

# Install the config and configversion files
INSTALL(FILES
    ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake
    ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake
    DESTINATION ${INSTALL_CONFIGDIR}
)

# Install the documentation
INSTALL(DIRECTORY
  ${CMAKE_CURRENT_BINARY_DIR}/docs/
  DESTINATION ${CMAKE_INSTALL_DOCDIR}
  OPTIONAL MESSAGE_NEVER
)

set(conda_prefix "$ENV{CONDA_PREFIX}")

if(CMAKE_INSTALL_PREFIX_INITIALIZED_TO_DEFAULT)
  set_property(CACHE CMAKE_INSTALL_PREFIX PROPERTY VALUE ${conda_prefix})
endif()

#---------------------------------------------------------------------#
#                      Compile library code                           #
#---------------------------------------------------------------------#
add_subdirectory (src/lib)

#---------------------------------------------------------------------#
#                      Compile utility program code                   #
#---------------------------------------------------------------------#
add_subdirectory (src/utils)

#---------------------------------------------------------------------#
#                      Compile HSPF code                              #
#---------------------------------------------------------------------#
add_subdirectory (src/hspf)

#---------------------------------------------------------------------#
#                      Include message code                           #
#---------------------------------------------------------------------#
add_subdirectory (src/msg)
