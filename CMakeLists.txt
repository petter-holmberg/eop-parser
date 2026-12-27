cmake_minimum_required (VERSION 3.16)

project (EopParser)

include_directories ("${PROJECT_SOURCE_DIR}/include")
set (CMAKE_BUILD_TYPE Release)

add_executable (eop_parser src/main.cpp src/eop_parser.cpp src/eop_ast.cpp)
set_target_properties (
    eop_parser
    PROPERTIES
    CXX_STANDARD 20
    CXX_STANDARD_REQUIRED YES
    CXX_EXTENSIONS NO
)
if (MSVC)
    target_compile_options (eop_parser PUBLIC /W4 /WX /permissive- /wd4715)
else ()
    target_compile_options (
        eop_parser
        PUBLIC
        -O3
        -Wall
        -Werror
        -Wextra
        -Wshadow
        -Wnon-virtual-dtor
        -Wno-old-style-cast
        -Wcast-align
        -Wunused
        -Woverloaded-virtual
        -Wpedantic
        -Wconversion
        -Wsign-conversion
        -Wdouble-promotion
        -Wformat=2
        -Wno-unused-variable
        -Wno-ignored-attributes
        -Wno-return-type
        -pedantic
    )
endif ()

include (CTest)
if (BUILD_TESTING)
    add_executable (parsing_tests tests/parsing.cpp)
    set_target_properties (
        parsing_tests
        PROPERTIES
        CXX_STANDARD 20
        CXX_STANDARD_REQUIRED YES
        CXX_EXTENSIONS NO
    )
    target_compile_options (parsing_tests PRIVATE $<TARGET_PROPERTY:eop_parser,COMPILE_OPTIONS>)
    add_test (NAME parsing_tests COMMAND parsing_tests)
    add_executable (eop_tests tests/eop.cpp src/eop_parser.cpp src/eop_ast.cpp)
    set_target_properties (eop_tests PROPERTIES CXX_STANDARD 20 CXX_STANDARD_REQUIRED YES CXX_EXTENSIONS NO)
    target_compile_options (eop_tests PRIVATE $<TARGET_PROPERTY:eop_parser,COMPILE_OPTIONS>)
    add_test (NAME eop_tests COMMAND eop_tests)
    find_program (POWERSHELL_EXECUTABLE NAMES pwsh powershell)
    if (POWERSHELL_EXECUTABLE)
        add_test (
            NAME eop_json_tests
            COMMAND "${POWERSHELL_EXECUTABLE}" -NoProfile -ExecutionPolicy Bypass
                -File "${CMAKE_CURRENT_SOURCE_DIR}/tests/check-json.ps1"
                -ParserTests "$<TARGET_FILE:eop_tests>"
        )
    endif ()
endif ()
