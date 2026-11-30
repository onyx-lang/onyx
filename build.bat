@echo off

REM Compile the compiler and the OVM runtime into onyx.exe / onyx.dll.
set COMPILER_FILES=compiler/src/library_main.c compiler/src/astnodes.c compiler/src/builtins.c compiler/src/checker.c compiler/src/clone.c compiler/src/doc.c compiler/src/entities.c compiler/src/errors.c compiler/src/lex.c compiler/src/parser.c compiler/src/types.c compiler/src/utils.c compiler/src/wasm_emit.c compiler/src/wasm_obj.c compiler/src/wasm_obj_write.c compiler/src/wasm_runtime.c compiler/src/extensions.c compiler/src/pb.c compiler/src/compilation_data.c
set OVM_FILES=interpreter/src/vm/vm.c interpreter/src/vm/program_loader.c interpreter/src/vm/disasm.c interpreter/src/vm/code_builder.c interpreter/src/wasm/instance.c interpreter/src/wasm/module.c interpreter/src/wasm/store.c interpreter/src/wasm/engine.c interpreter/src/wasm/func.c interpreter/src/wasm/trap.c interpreter/src/wasm/memory.c interpreter/src/wasm/config.c interpreter/src/wasm/value.c interpreter/src/wasm/type.c interpreter/src/wasm/table.c interpreter/src/wasm/ref.c interpreter/src/wasm/global.c interpreter/src/wasm/frame.c interpreter/src/wasm/extern.c interpreter/src/debug/debug_thread.c interpreter/src/debug/debug_info_builder.c interpreter/src/debug/debug_info.c interpreter/src/debug/debug_runtime_values.c interpreter/src/debug/debug_host.c interpreter/src/jit/x86_64.c interpreter/src/jit/jit.c interpreter/src/jit/emit.c interpreter/src/jit/arm64.c interpreter/src/jit/aot.c

if "%1" == "1" (
    set FLAGS=/Od /MTd /Z7
) else (
    set FLAGS=/O2 /MT /Z7
)

for /f "delims=" %%i in ('cd') do set PWD=%%i

set LINK_OPTIONS=ws2_32.lib Advapi32.lib userenv.lib bcrypt.lib kernel32.lib /NODEFAULTLIB:msvcrt.lib /NODEFAULTLIB:libcmtd.lib /NODEFAULTLIB:msvcrtd.lib
set FLAGS=%FLAGS% "/I%PWD%\shared\include" "/I%PWD%\interpreter\include" /DONYX_RUNTIME_LIBRARY=ovmwasm /DUSE_OVM_DEBUGGER

rc.exe misc/icon_resource.rc
cl.exe %FLAGS% /Icompiler/include /std:c17 /TC /DONYX_BUILDING "/DWASM_API_EXTERN=__declspec(dllexport)" %COMPILER_FILES% compiler/cli/main.c %OVM_FILES% /link /IGNORE:4217 %LINK_OPTIONS% /DEBUG /OUT:onyx.exe /incremental:no /opt:ref /subsystem:console misc\icon_resource.res

REM Don't continue if we had compilation errors. This prevents CI to succeed.
if %ERRORLEVEL% neq 0 (
    echo Compiler compilation failed.
    exit /b %ERRORLEVEL%
)

cl.exe %FLAGS% /Icompiler/include /std:c17 /TC /DONYX_BUILDING "/DWASM_API_EXTERN=__declspec(dllexport)" %COMPILER_FILES% %OVM_FILES% /link /DLL /IGNORE:4217 %LINK_OPTIONS% /OUT:onyx.dll

REM Don't continue if we had compilation errors. This prevents CI to succeed.
if %ERRORLEVEL% neq 0 (
    echo Compiler library compilation failed.
    exit /b %ERRORLEVEL%
)

REM Native library Onyx itself loads for #library "onyx_autocompiler".
cl.exe %FLAGS% /Icompiler/include /std:c17 /TC /LD compiler/src/autocompiler_binding.c /link onyx.lib %LINK_OPTIONS% /OUT:onyx_autocompiler.dll

if %ERRORLEVEL% neq 0 (
    echo Auto-compiler library compilation failed.
    exit /b %ERRORLEVEL%
)

del *.pdb > NUL 2> NUL
del *.ilk > NUL 2> NUL
del *.obj > NUL 2> NUL
del *.exp > NUL 2> NUL
del misc\icon_resource.res

cl /MT /std:c17 /TC /I compiler/include /I shared/include /D_USRDLL /D_WINDLL runtime\onyx_runtime.c /link /DLL ws2_32.lib bcrypt.lib Synchronization.lib kernel32.lib /OUT:onyx_runtime.dll

if %ERRORLEVEL% neq 0 (
    echo Onyx runtime compilation failed.
    exit /b %ERRORLEVEL%
)

del onyx_runtime.obj
del onyx_runtime.lib
del onyx_runtime.exp

if "%1" == "dist" (
    mkdir dist
    xcopy core dist\core /s /e /h /I
    xcopy examples dist\examples /s /e /h /I

    mkdir dist\misc
    copy misc\onyx-windows.sublime-build dist\misc\onyx-windows.sublime-build
    copy misc\onyx-mode.el dist\misc\onyx-mode.el
    copy misc\onyx.sublime-syntax dist\misc\onyx.sublime-syntax
    copy misc\vscode\onyxlang-0.1.9.vsix dist\misc\onyxlang-0.1.9.vsix

    mkdir dist\include
    copy shared\include\onyx.h dist\include\onyx.h

    mkdir dist\lib
    copy onyx_runtime.dll dist\lib\onyx_runtime.dll
    copy onyx.dll dist\lib\onyx.dll
    copy onyx.lib dist\lib\onyx.lib
    copy onyx_autocompiler.dll dist\lib\onyx_autocompiler.dll
    copy onyx.exe dist\onyx.exe

    mkdir dist\tools
    copy scripts\onyx-pkg.onyx dist\tools\onyx-pkg.onyx
    mkdir dist\tools\pkg_templates
    copy scripts\default.json  dist\tools\pkg_templates\default.json
    copy scripts\lsp.wasm dist\tools\lsp.wasm

    powershell Compress-Archive dist onyx.zip
    move onyx.zip dist/onyx.zip
)
