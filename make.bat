@echo off
mkdir derived\bin 2> NUL
mkdir derived\lst 2> NUL
IF %1.==. GOTO NOOPT

cd src
IF %1.==pasmo. GOTO ASM
IF %1.==tniasm. GOTO ASM
:NOOPT
echo usage make.bat [pasmo or tniasm]
GOTO QUIT
:ASM
FOR %%i IN (main_msx1;main_msx2;main_msx2+;main_msxtr) DO call ..\build %%i %1
FOR %%i IN (sub_msx2;sub_msx2+;sub_msxtr;music;music_cart;music_msxtr;kanji_driver;arabic;logo_msx1;logo_msx2;logo_msx2+) DO call ..\build %%i %1
FOR %%i IN (main_msx1_eu;main_msx2_eu;main_msx2+_eu;main_msxtr_eu) DO call ..\build %%i %1
FOR %%i IN (main_msx1_jp;main_msx2_jp;main_msx2+_jp;main_msxtr_jp) DO call ..\build %%i %1
FOR %%i IN (main_msx1_br;main_msx2_br;main_msx2+_br;main_msxtr_br) DO call ..\build %%i %1
copy /b kanji16.bin ..\derived\bin\cbios_kanji.rom > NUL
IF NOT %1.==pasmo. GOTO END
pasmo -I disk disk\disk.asm ..\derived\bin\cbios_disk.rom
rem The MSX-DOS 2 ROMs, the cartridge's and the turbo R's: four banks, each filled up to 16 KB. See the Makefile.
mkdir ..\derived\disk2 2> NUL
FOR %%i IN (resident;slots;rom;kernel;basic;dos1sys) DO pasmo -I disk2\places -I disk2 -I ..\derived\disk2 disk2\%%i.asm ..\derived\disk2\%%i.bin
cd ..\derived\disk2
FOR %%i IN (rom;kernel;basic;dos1sys) DO > bank.asm echo  incbin "%%i.bin"&>> bank.asm echo  ds 16384-$, 255&pasmo bank.asm %%i.rom
copy /b rom.rom+kernel.rom+basic.rom+dos1sys.rom ..\bin\cbios_dos2.rom > NUL
cd ..\..\src
mkdir ..\derived\disk2_msxtr 2> NUL
FOR %%i IN (resident;slots;rom;kernel;basic;dos1sys) DO pasmo -I disk2\places_msxtr -I disk2 -I ..\derived\disk2_msxtr disk2\%%i.asm ..\derived\disk2_msxtr\%%i.bin
cd ..\derived\disk2_msxtr
FOR %%i IN (rom;kernel;basic;dos1sys) DO > bank.asm echo  incbin "%%i.bin"&>> bank.asm echo  ds 16384-$, 255&pasmo bank.asm %%i.rom
copy /b rom.rom+kernel.rom+basic.rom+dos1sys.rom ..\bin\cbios_dos2_msxtr.rom > NUL
cd ..\..\src
:END
cd ..
rem The turbo R's one ROM chip: see the Makefile.
FOR %%i IN (327680;98304;16384) DO del derived\%%i 2> NUL
FOR %%i IN (327680;98304;16384) DO fsutil file createnew derived\%%i %%i > NUL
pasmo src\kanji_dict.asm derived\kanji_dict.bin
> derived\fill.asm echo  ds 47104, 255
pasmo derived\fill.asm derived\fill.bin
copy /b derived\kanji_dict.bin+src\kanji_words.bin+derived\fill.bin+derived\fill.bin+derived\fill.bin+derived\fill.bin derived\bin\cbios_kanji_dict.rom > NUL
FOR %%i IN (msxtr;msxtr_eu;msxtr_jp;msxtr_br) DO copy /b derived\327680+derived\bin\cbios_main_%%i.rom+derived\98304+derived\bin\cbios_sub_msxtr.rom+derived\bin\cbios_kanji_driver.rom+derived\16384 derived\bin\cbios_%%i.rom > NUL
copy /b derived\bin\cbios_music_cart.rom+derived\bin\cbios_music_cart.rom+derived\bin\cbios_music_cart.rom+derived\bin\cbios_music_cart.rom derived\bin\cbios_music_cart_64k.rom > NUL
:QUIT
