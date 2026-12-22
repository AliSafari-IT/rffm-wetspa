cmake_minimum_required(VERSION 3.20)
project(wetspa VERSION 2.0.0 LANGUAGES Fortran)

if(NOT CMAKE_BUILD_TYPE)
  set(CMAKE_BUILD_TYPE Release)
endif()

if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
  set(WETSPA_WARN -Wall -Wextra -Wno-compare-reals -Wno-conversion -Wno-maybe-uninitialized -fimplicit-none)
  set(CMAKE_Fortran_FLAGS_RELEASE "-O2")
  set(CMAKE_Fortran_FLAGS_DEBUG "-O0 -g -fcheck=all -fbacktrace -ffpe-trap=invalid,zero,overflow")
endif()

add_library(wetspa_core
  src/wetspa_kinds.f90
  src/wetspa_io.f90
  src/wetspa_gridded.f90
  src/wetspa_processes.f90
  src/wetspa_calendar.f90
  src/wetspa_iuh.f90
  src/wetspa_network.f90
  src/wetspa_semi.f90
  src/wetspa_config.f90
  src/wetspa_model.f90
)
target_compile_options(wetspa_core PRIVATE ${WETSPA_WARN})
set_target_properties(wetspa_core PROPERTIES Fortran_MODULE_DIRECTORY ${CMAKE_BINARY_DIR}/mod)
target_include_directories(wetspa_core PUBLIC ${CMAKE_BINARY_DIR}/mod)

add_executable(wetspa app/main.f90)
target_link_libraries(wetspa PRIVATE wetspa_core)
install(TARGETS wetspa RUNTIME DESTINATION bin)

include(CTest)
if(BUILD_TESTING)
  add_executable(test_wetspa test/test_wetspa.f90)
  target_link_libraries(test_wetspa PRIVATE wetspa_core)
  add_test(NAME unit COMMAND test_wetspa)
endif()
