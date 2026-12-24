cmake_minimum_required(VERSION 3.20)
project(raskellcc C)

set(CMAKE_C_STANDARD 99)
set(CMAKE_C_STANDARD_REQUIRED ON)

add_executable(raskellcc
  lexer.c
  parser.c
  codegen.c
  main.c
)

target_include_directories(raskellcc PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})

find_library(MATH_LIBRARY m)
if(MATH_LIBRARY)
  target_link_libraries(raskellcc PRIVATE ${MATH_LIBRARY})
endif()

if(WIN32)
  target_link_libraries(raskellcc PRIVATE ws2_32)
endif()

install(TARGETS raskellcc RUNTIME DESTINATION bin)
