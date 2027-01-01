# Select your assembler:
Z80_ASSEMBLER?=pasmo
#Z80_ASSEMBLER?=z80-as
#Z80_ASSEMBLER?=sjasm
#Z80_ASSEMBLER?=tniasm

PACKAGE_NAME:=cbios
VERSION:=$(shell cat version.txt)
PACKAGE_FULL:=$(PACKAGE_NAME)-$(VERSION)

ROMS:=main_msx1 main_msx1_eu main_msx1_jp main_msx1_br \
	main_msx2 main_msx2_eu main_msx2_jp main_msx2_br main_msx2+ \
	main_msx2+_eu main_msx2+_jp main_msx2+_br main_msxtr \
	main_msxtr_eu main_msxtr_jp main_msxtr_br \
	sub_msx2 sub_msx2+ sub_msxtr logo_msx1 logo_msx2 logo_msx2+ music music_cart music_msxtr \
	kanji_driver arabic
ROMS_FULLPATH:=$(ROMS:%=derived/bin/cbios_%.rom)

# If needed override location of pasmo.
PASMO=pasmo

# Mark all logical targets as such.
.PHONY: all dist clean list_stub

all: $(ROMS_FULLPATH)

ifeq ($(Z80_ASSEMBLER),sjasm)
# Workaround for SjASM producing output file even if assembly failed.
.DELETE_ON_ERROR: $(ROMS_FULLPATH)
endif

ifeq ($(Z80_ASSEMBLER),z80-as)
# Z80-as can only place code into relocatable sections, we preprocess the sections and use
# z80-ld to produce the final .rom files
ASMDIR=derived/asm
SEDSCR = -e 's/ds[ \t]\+\(\$$[0-9a-fA-F]\+[ \t]*-[ \t]*\$$\)/ds\tABS0+\1/' \
	-e 's/[ \t]\+org[ \t]\+\(\$$[0-9a-fA-F]\+\|[0-9]\+\)/\
	;\0\nABS0: equ \$$-\1\n;;;-Ttext \1 --entry \1/'  \
	-e 's:\.\./derived/asm/::'
else
ASMDIR=src
endif

$(ROMS_FULLPATH): derived/bin/cbios_%.rom: vdep/%.asm
	@echo "Assembling: $(<:vdep/%=$(ASMDIR)/%)"
	@mkdir -p $(@D)
	@mkdir -p derived/lst
ifeq ($(Z80_ASSEMBLER),sjasm)
	@sjasm -iderived/asm -l $(<:vdep/%=src/%) $@ $(@:derived/bin/%.rom=derived/lst/%.lst)
endif
ifeq ($(Z80_ASSEMBLER),pasmo)
	@$(PASMO) -I src -I derived/asm $(<:vdep/%=src/%) \
		$@ $(@:derived/bin/%.rom=derived/lst/%.lst)
endif
ifeq ($(Z80_ASSEMBLER),tniasm)
	@cd src && tniasm ../tools/tniasm-compat $(<:vdep/%=%) ../$@ $(@:derived/bin/%.rom=derived/lst/%.sym)
endif
ifeq ($(Z80_ASSEMBLER),z80-as)
	@mkdir -p derived/obj
	@z80-as -I derived/asm -I src $(<:vdep/%=$(ASMDIR)/%) -Wall \
		-o $(@:derived/bin/%.rom=derived/obj/%.o) \
		-as=$(@:derived/bin/%.rom=derived/lst/%.lst)
	@z80-ld -n --oformat binary $(@:derived/bin/%.rom=derived/obj/%.o) `\
		grep "^;;;-Ttext" $(<:vdep/%=$(ASMDIR)/%) | \
		sed -e "s/;//g" -e 's/\\$$/0x/g'` -o $@
endif

# BASIC, in every main ROM. The scan for dependencies below leaves its files out.
$(filter derived/bin/cbios_main_%,$(ROMS_FULLPATH)): $(wildcard src/basic/*)

# zerobas's disk ROM, pasmo only: see src/disk/README.txt.
ROMS_FULLPATH+=derived/bin/cbios_disk.rom
all: derived/bin/cbios_disk.rom
derived/bin/cbios_disk.rom: $(wildcard src/disk/* src/disk/basic/*)
	@echo "Assembling: src/disk/disk.asm"
	@mkdir -p $(@D) derived/lst
	@$(PASMO) -I src/disk src/disk/disk.asm $@ derived/lst/cbios_disk.lst

# zerobas's MSX-DOS 2 ROMs, pasmo only: see src/disk2/README.txt. cbios_dos2.rom is the C-BIOS_MSX-DOS2 cartridge, which does
# as kernel 2.20; cbios_dos2_msxtr.rom is in the turbo R machines, as their 2.31.
# Four banks of 16 KB. The first one holds two of the other pieces, which move to RAM at the start; src/disk2/places/
# has their addresses and the version, ready-made, and places_msxtr/ those of the turbo R's.
define dos2_rom
ROMS_FULLPATH+=derived/bin/cbios_dos2$(1).rom
all: derived/bin/cbios_dos2$(1).rom
derived/disk2$(1)/%.bin: src/disk2/%.asm $$(wildcard src/disk2/* src/disk2/places$(1)/*)
	@echo "Assembling: $$< ($$(@D))"
	@mkdir -p $$(@D)
	@$$(PASMO) -I src/disk2/places$(1) -I src/disk2 -I derived/disk2$(1) $$< $$@
derived/disk2$(1)/rom.bin: derived/disk2$(1)/resident.bin derived/disk2$(1)/slots.bin
derived/bin/cbios_dos2$(1).rom: $(patsubst %,derived/disk2$(1)/%.bin,rom kernel basic dos1sys)
	@echo "Joining: $$@"
	@mkdir -p $$(@D)
	@for i in $$^; do cat $$$$i; head -c $$$$((16384 - $$$$(wc -c < $$$$i))) /dev/zero | LC_ALL=C tr '\000' '\377'; done > $$@
endef
$(eval $(call dos2_rom))
$(eval $(call dos2_rom,_msxtr))

# The kanji font of the Japanese MSX2 and of every MSX2+ and turbo R: see src/kanji16-license.txt.
ROMS_FULLPATH+=derived/bin/cbios_kanji.rom
all: derived/bin/cbios_kanji.rom
derived/bin/cbios_kanji.rom: src/kanji16.bin
	@echo "Copying: $<"
	@mkdir -p $(@D)
	@cp $< $@

# The kanji dictionary, pasmo only: the program and behind it the words, filled up to 512 KB. The words are from Pubdic+: see
# src/kanji_words-license.txt.
ROMS_FULLPATH+=derived/bin/cbios_kanji_dict.rom
all: derived/bin/cbios_kanji_dict.rom
derived/bin/cbios_kanji_dict.rom: src/kanji_dict.asm src/kanji_words.bin
	@echo "Assembling: $<"
	@mkdir -p $(@D) derived/dict
	@$(PASMO) $< derived/dict/kanji_dict.bin derived/dict/kanji_dict.sym
	@for i in derived/dict/kanji_dict.bin src/kanji_words.bin; do cat $$i; done > derived/dict/both.bin
	@(cat derived/dict/both.bin; head -c $$((524288 - $$(wc -c < derived/dict/both.bin))) /dev/zero | LC_ALL=C tr '\000' '\377') > $@

# The turbo R's one ROM chip, for each country, in blocks of 8 KB: 40-43 the main ROM, 56-57 the
# sub-ROM. DRAM mode shows RAM in the place of those blocks. The rest is empty.
MSXTR_ROMS:=$(patsubst %,derived/bin/cbios_%.rom,msxtr msxtr_eu msxtr_jp msxtr_br)
ROMS_FULLPATH+=$(MSXTR_ROMS)
all: $(MSXTR_ROMS)
$(MSXTR_ROMS): derived/bin/cbios_%.rom: derived/bin/cbios_main_%.rom derived/bin/cbios_sub_msxtr.rom \
		derived/bin/cbios_kanji_driver.rom
	@echo "Joining: $^"
	@(head -c 327680 /dev/zero; cat $<; head -c 98304 /dev/zero; \
		cat $(word 2,$^) $(word 3,$^); head -c 16384 /dev/zero) > $@

# The FM music cartridge's ROM, four times: an FM-PAC has four banks of 16 KB,
# and openMSX reads past the end of a file that does not have them all.
ROMS_FULLPATH+=derived/bin/cbios_music_cart_64k.rom
all: derived/bin/cbios_music_cart_64k.rom
derived/bin/cbios_music_cart_64k.rom: derived/bin/cbios_music_cart.rom
	@echo "Joining: $@"
	@cat $< $< $< $< > $@

ifeq ($(filter clean,$(MAKECMDGOALS)),)

# Include main dependency files.
-include $(ROMS:%=derived/dep/%.dep)

derived/dep/%.dep: src/%.asm
	@echo "Depending: $<"
	@mkdir -p $(@D)
	@echo "INCLUDES:=" > $@
	@sed -n '/"basic\//d;/include/s/^[\t ]*include[\t ]*"\(\.\.\/derived\/asm\/\)\{0,1\}\([^"]*\)".*$$/INCLUDES+=\2/p' \
		< $< >> $@
	@echo "INCBINS:=" >> $@
	@sed -n '/incbin/s/^[\t ]*incbin[\t ]*"\(\.\.\/derived\/asm\/\)\{0,1\}\([^"]*\)".*$$/INCBINS+=\2/p' \
		< $< >> $@
	@echo ".SECONDARY: $(<:src/%=vdep/%)" >> $@
	@echo "$(<:src/%=vdep/%): $(<:src/%=$(ASMDIR)/%)" >> $@
	@echo "$(<:src/%=vdep/%): \$$(INCLUDES:%=vdep/%) \$$(INCBINS:%=src/%)" >> $@
	@echo "ifneq (\$$(INCLUDES),)" >> $@
	@echo "-include \$$(INCLUDES:%.asm=derived/dep/%.dep)" >> $@
	@echo "endif" >> $@
else
# Clean build -> treat all dependencies as outdated.
.PHONY: $(ROMS:%=vdep/%.asm)
endif

ifneq ($(ASMDIR),src)
$(ASMDIR)/%.asm: src/%.asm
	@echo "Preprocessing: $<"
	@mkdir -p $(@D)
	@sed $(SEDSCR) \
		< $< > $@
endif

clean:
	@rm -rf derived

dist: all
	@rm -rf derived/dist
	@mkdir -p derived/dist/$(PACKAGE_FULL)
	@cp Makefile version.txt CHANGELOG.md *.bat derived/dist/$(PACKAGE_FULL)
	@cp -R configs doc src tools derived/dist/$(PACKAGE_FULL)
	@SCRIPT=derived/dist/inject_sha1.sed \
		&& shasum -a1 $(ROMS_FULLPATH) | sed -nf tools/subst_sha1.sed > $$SCRIPT \
		&& sed -i'~' -f $$SCRIPT \
			derived/dist/$(PACKAGE_FULL)/configs/openMSX/*.xml \
			derived/dist/$(PACKAGE_FULL)/configs/openMSX/extensions/*.xml \
		&& rm $$SCRIPT derived/dist/$(PACKAGE_FULL)/configs/openMSX/*~ \
			derived/dist/$(PACKAGE_FULL)/configs/openMSX/extensions/*~
	@mkdir -p derived/dist/$(PACKAGE_FULL)/roms
	@cp $(ROMS_FULLPATH) derived/dist/$(PACKAGE_FULL)/roms
	@cd derived/dist ; zip -9 -X -D -r $(PACKAGE_FULL).zip $(PACKAGE_FULL)

list_stub:
	cd src && grep -n _text *.asm | grep ',0$$' | awk '{print $$1}' | sed -e 's/_text://'
