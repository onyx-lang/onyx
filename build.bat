@echo off

REM Compile the compiler into onyx.exe / onyx.dll.
REM
REM Options (any order):
REM   ovm, ovmwasm   Link the built-in OVM runtime. This is the default.
REM   wasmer         Link shared\lib\windows_x86_64\lib\wasmer.lib.
REM   1              Debug compile (/Od /MTd).
REM   dist           Copy a release tree to dist\ and zip it.

set EXECUTION_FILES=execution/src/embedding.c execution/src/wasm_runtime.c execution/src/native_library.c
set COMPILER_FILES=compiler/src/library_main.c compiler/src/astnodes.c compiler/src/builtins.c compiler/src/checker.c compiler/src/clone.c compiler/src/doc.c compiler/src/entities.c compiler/src/errors.c compiler/src/lex.c compiler/src/parser.c compiler/src/types.c compiler/src/utils.c compiler/src/wasm_emit.c compiler/src/wasm_obj.c compiler/src/wasm_obj_write.c compiler/src/extensions.c compiler/src/pb.c compiler/src/compilation_data.c
set OVM_FILES=interpreter/src/vm/vm.c interpreter/src/vm/program_loader.c interpreter/src/vm/disasm.c interpreter/src/vm/code_builder.c interpreter/src/wasm/instance.c interpreter/src/wasm/module.c interpreter/src/wasm/store.c interpreter/src/wasm/engine.c interpreter/src/wasm/func.c interpreter/src/wasm/trap.c interpreter/src/wasm/memory.c interpreter/src/wasm/config.c interpreter/src/wasm/value.c interpreter/src/wasm/type.c interpreter/src/wasm/table.c interpreter/src/wasm/ref.c interpreter/src/wasm/global.c interpreter/src/wasm/frame.c interpreter/src/wasm/extern.c interpreter/src/wasm/dylink.c interpreter/src/debug/debug_thread.c interpreter/src/debug/debug_info_builder.c interpreter/src/debug/debug_info.c interpreter/src/debug/debug_runtime_values.c interpreter/src/debug/debug_host.c interpreter/src/jit/x86_64.c interpreter/src/jit/jit.c interpreter/src/jit/emit.c interpreter/src/jit/arm64.c interpreter/src/jit/aot.c

set RUNTIME=ovm
set DO_DIST=
set DEBUG_BUILD=

:parse_args
if "%~1"=="" goto args_done
if "%~1"=="1" (
    set DEBUG_BUILD=1
    shift
    goto parse_args
)
if /I "%~1"=="dist" (
    set DO_DIST=1
    shift
    goto parse_args
)
if /I "%~1"=="wasmer" (
    set RUNTIME=wasmer
    shift
    goto parse_args
)
if /I "%~1"=="ovm" (
    set RUNTIME=ovm
    shift
    goto parse_args
)
if /I "%~1"=="ovmwasm" (
    set RUNTIME=ovm
    shift
    goto parse_args
)
echo Unknown build option "%~1". Expected: 1, dist, wasmer, ovm
exit /b 1

:args_done

if "%DEBUG_BUILD%"=="1" (
    set FLAGS=/Od /MTd /Z7
) else (
    set FLAGS=/O2 /MT /Z7
)

for /f "delims=" %%i in ('cd') do set PWD=%%i

set LINK_OPTIONS=ws2_32.lib Advapi32.lib userenv.lib bcrypt.lib kernel32.lib /NODEFAULTLIB:msvcrt.lib /NODEFAULTLIB:libcmtd.lib /NODEFAULTLIB:msvcrtd.lib
set FLAGS=%FLAGS% "/I%PWD%\shared\include"

REM Keep this out of a parenthesized block. __declspec(dllexport) contains
REM parentheses, which cmd treats as the end of an if block.
if /I "%RUNTIME%"=="wasmer" goto runtime_wasmer

echo Building with OVM
set FFI_LIBS="shared\lib\windows_x86_64\lib\ffi.lib"
set LINK_OPTIONS=%FFI_LIBS% %LINK_OPTIONS%
set FLAGS=%FLAGS% /DUSE_FFI /Ishared\lib\windows_x86_64\include
set FLAGS=%FLAGS% "/I%PWD%\interpreter\include" /DONYX_RUNTIME_LIBRARY=ovmwasm /DONYX_USE_OVM /DENABLE_DEBUG_INFO
set WASM_EXPORT=/DWASM_API_EXTERN=__declspec(dllexport)
goto runtime_done

:runtime_wasmer
echo Building with Wasmer
set FLAGS=%FLAGS% /DONYX_RUNTIME_LIBRARY=wasmer
set LINK_OPTIONS="%PWD%\shared\lib\windows_x86_64\lib\wasmer.lib" %LINK_OPTIONS%
set OVM_FILES=
set WASM_EXPORT=

:runtime_done

rc.exe misc/icon_resource.rc
cl.exe %FLAGS% /Icompiler/include /std:c17 /TC /DONYX_BUILDING %WASM_EXPORT% %COMPILER_FILES% %EXECUTION_FILES% compiler/cli/main.c %OVM_FILES% /link /IGNORE:4217 %LINK_OPTIONS% /DEBUG /OUT:onyx.exe /incremental:no /opt:ref /subsystem:console misc\icon_resource.res

REM Don't continue if we had compilation errors. This prevents CI to succeed.
if %ERRORLEVEL% neq 0 (
    echo Compiler compilation failed.
    exit /b %ERRORLEVEL%
)

cl.exe %FLAGS% /Icompiler/include /std:c17 /TC /DONYX_BUILDING %WASM_EXPORT% %COMPILER_FILES% %EXECUTION_FILES% %OVM_FILES% /link /DLL /IGNORE:4217 %LINK_OPTIONS% /OUT:onyx.dll

REM Don't continue if we had compilation errors. This prevents CI to succeed.
if %ERRORLEVEL% neq 0 (
    echo Compiler library compilation failed.
    exit /b %ERRORLEVEL%
)

REM Native library Onyx itself loads for #library "onyx_autocompiler".
cl.exe %FLAGS% /Icompiler/include /std:c17 /TC /LD /Iexecution/bindings compiler/src/autocompiler_binding.c /link onyx.lib %LINK_OPTIONS% /OUT:onyx_autocompiler.dll

if %ERRORLEVEL% neq 0 (
    echo Auto-compiler library compilation failed.
    exit /b %ERRORLEVEL%
)

del *.pdb > NUL 2> NUL
del *.ilk > NUL 2> NUL
del *.exp > NUL 2> NUL
del misc\icon_resource.res

cl /MT /std:c17 /TC /I compiler/include /I shared/include /D_USRDLL /D_WINDLL runtime\onyx_runtime.c /link /DLL ws2_32.lib bcrypt.lib Synchronization.lib kernel32.lib /OUT:onyx_runtime.dll

if %ERRORLEVEL% neq 0 (
    echo Onyx runtime compilation failed.
    exit /b %ERRORLEVEL%
)

if /I "%RUNTIME%"=="wasmer" goto native_done
cl %FLAGS% /std:c17 /TC /c execution/src/native_main.c || exit /b 1
(for %%f in (%OVM_FILES%) do @echo %%~nf.obj) > onyx_native.rsp
lib.exe /nologo /OUT:onyx_native.lib native_main.obj wasm_runtime.obj native_library.obj onyx_runtime.obj %FFI_LIBS% @onyx_native.rsp || exit /b 1
del onyx_native.rsp
:native_done
del *.obj > NUL 2> NUL
del onyx_runtime.lib
del onyx_runtime.exp

if "%DO_DIST%"=="1" (
    mkdir dist
    xcopy core dist\core /s /e /h /I
    xcopy examples dist\examples /s /e /h /I

    mkdir dist\misc
    if /I "%RUNTIME%"=="ovm" copy shared\lib\libffi-LICENSE dist\misc\libffi-LICENSE
    copy misc\onyx-windows.sublime-build dist\misc\onyx-windows.sublime-build
    copy misc\onyx-mode.el dist\misc\onyx-mode.el
    copy misc\onyx.sublime-syntax dist\misc\onyx.sublime-syntax
    copy misc\vscode\onyxlang-0.1.9.vsix dist\misc\onyxlang-0.1.9.vsix

    mkdir dist\include
    copy shared\include\onyx.h dist\include\onyx.h
    copy shared\include\onyx_execution.h dist\include\onyx_execution.h
    copy shared\include\onyx_library.h dist\include\onyx_library.h
    copy shared\include\wasm.h dist\include\wasm.h

    mkdir dist\lib
    copy onyx_runtime.dll dist\lib\onyx_runtime.dll
    copy onyx.dll dist\lib\onyx.dll
    if /I "%RUNTIME%"=="ovm" copy onyx_native.lib dist\lib\onyx_native.lib
    copy onyx.lib dist\lib\onyx.lib
    copy onyx_autocompiler.dll dist\lib\onyx_autocompiler.dll
    copy onyx.exe dist\onyx.exe

    mkdir dist\tools
    if /I "%RUNTIME%"=="ovm" (
        setlocal
        set "ONYX_PATH=%CD%\dist"
        dist\onyx.exe build -r onyx -o dist\tools\bindgen.wasm scripts\bindgen.onyx || exit /b 1
        endlocal
    )
    copy scripts\onyx-pkg.onyx dist\tools\onyx-pkg.onyx
    mkdir dist\tools\pkg_templates
    copy scripts\default.json  dist\tools\pkg_templates\default.json
    copy scripts\lsp.wasm dist\tools\lsp.wasm

    powershell Compress-Archive dist onyx.zip
    move onyx.zip dist/onyx.zip
)
