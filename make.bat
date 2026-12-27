@echo off
mkdir derived\bin 2> NUL
mkdir derived\lst 2> NUL
IF %1.==. GOTO NOOPT

rem -- TODO: get the SVN version of Changelog into version.asm
mkdir derived\asm 2> NUL
del derived\asm\version.asm 2> NUL
echo db "C-BIOS "> derived\asm\version.asm
echo incbin "../version.txt">> derived\asm\version.asm
echo db "   cbios.github.io">> derived\asm\version.asm

cd src
IF %1.==pasmo. GOTO ASM
IF %1.==tniasm. GOTO ASM
:NOOPT
echo usage make.bat [pasmo or tniasm]
GOTO QUIT
:ASM
FOR %%i IN (main_msx1;main_msx2;main_msx2+;main_msxtr) DO call ..\build %%i %1
FOR %%i IN (basic;sub_msx2;sub_msx2+;sub_msxtr;music;music_cart;music_msxtr;kanji_driver;logo_msx1;logo_msx2;logo_msx2+) DO call ..\build %%i %1
FOR %%i IN (main_msx1_eu;main_msx2_eu;main_msx2+_eu;main_msxtr_eu) DO call ..\build %%i %1
FOR %%i IN (main_msx1_jp;main_msx2_jp;main_msx2+_jp;main_msxtr_jp) DO call ..\build %%i %1
FOR %%i IN (main_msx1_br;main_msx2_br;main_msx2+_br;main_msxtr_br) DO call ..\build %%i %1
IF %1.==pasmo. pasmo -I disk disk\disk.asm ..\derived\bin\cbios_disk.rom
copy /b kanji16.bin ..\derived\bin\cbios_kanji.rom > NUL
:END
cd ..
rem The turbo R's one ROM chip: see the Makefile.
FOR %%i IN (327680;98304;16384) DO del derived\%%i 2> NUL
FOR %%i IN (327680;98304;16384) DO fsutil file createnew derived\%%i %%i > NUL
FOR %%i IN (msxtr;msxtr_eu;msxtr_jp;msxtr_br) DO copy /b derived\327680+derived\bin\cbios_main_%%i.rom+derived\98304+derived\bin\cbios_sub_msxtr.rom+derived\bin\cbios_kanji_driver.rom+derived\16384 derived\bin\cbios_%%i.rom > NUL
copy /b derived\bin\cbios_music_cart.rom+derived\bin\cbios_music_cart.rom+derived\bin\cbios_music_cart.rom+derived\bin\cbios_music_cart.rom derived\bin\cbios_music_cart_64k.rom > NUL
:QUIT
