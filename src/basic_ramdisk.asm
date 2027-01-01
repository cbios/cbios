; The RAM disk of BASIC on MSX2 and up: CALL MEMINI, MFILES, MKILL and MNAME, and files on the device MEM:
;
; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; CLEAN-ROOM: own code. What the statements accept, print and refuse, where the files are in the RAM and what a file's block holds
; was measured on three machines (evidence/ramdisk_probe.out, evidence/ramdiskplace_probe.out); what page 0 of the RAM disk holds
; is our own choice.
;
; Included by basic_sub.asm. BASIC finds the statements and the device as it finds a cartridge's: the sub-ROM's header has a
; STATEMENT and a DEVICE word, and its place in SLTATR says so (search_roms, main.asm). Both are called in page 0, with BASIC in page 1.
;
; The disk is the RAM under the ROMs, $0000-$7FFF of the slot that has page 3, in 256-byte pages:
;   page 0       byte 0 = the number of pages; byte n, for page n: 0 = free, $FF = a file's last page, else the file's next page
;   pages 1, 2   32 files of 16 bytes: +0 the name (0 = no file), +11 the first page (0 = none), +12 the length, +14 1 = open
;   from page 3  the files
; This code is in page 0 too, so every byte goes through the main ROM's RDSLT and WRSLT.
;
; A file's block: +0 the mode, +1 the address of the file's 16 bytes, +5 the position, high byte first (its bit 7 = 1: a byte was given
; back, and the position is the first one of the page in the buffer), +7 the page in the buffer - 2
; (0 = none yet), +9 the buffer.

MEM_SLOT:       equ     $FD09           ; the RAM's slot + $40, 0 = no RAM disk: the published SLTWRK entry of the BIOS's own slot
MEM_FILES:      equ     $0100
MEM_FIRST:      equ     3               ; the first page for files
BAS_OUTDO:      equ     $0018           ; A to the screen, or where PRINT's output goes
BAS_CRDONZ:     equ     $7323           ; a new line, unless at the start of one
BAS_NAMFIL:     equ     $6A0E           ; the file's name at HL, a string expression, into FILNAM

mem_statements:
                db      "MEMINI",0
                dw      mem_memini
                db      "MFILES",0
                dw      mem_mfiles
                db      "MKILL",0
                dw      mem_mkill
                db      "MNAME",0
                dw      mem_mname
                db      0

; CALL with the name in PROCNM, HL = the text behind it. Out: CF = 0, HL behind the statement; CF = 1: not one of these
mem_call:
                push    hl
                ld      hl,mem_statements
mem_call_try:
                ld      de,PROCNM
mem_call_char:
                ld      a,(de)
                inc     de
                cp      (hl)
                inc     hl
                jr      nz,mem_call_other
                or      a
                jr      nz,mem_call_char
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                ex      (sp),hl                 ; the statement's routine comes next
                dec     hl
                jp      bas_next
mem_call_other:
                dec     hl
mem_call_skip:
                ld      a,(hl)
                inc     hl
                or      a
                jr      nz,mem_call_skip
                inc     hl
                inc     hl
                or      (hl)
                jr      nz,mem_call_try
                pop     hl
                scf
                ret

; CALL MEMINI[(n)]: a new, empty RAM disk in n + 1 bytes, 32767 without n
mem_memini:
                ld      de,32767
                jr      z,mem_memini_size
                call    bas_index_open
                bit     7,d
                jp      nz,bas_illegal
                call    bas_index_close
                ld      a,(hl)
                cp      ':'
                jr      z,mem_memini_size
                or      a                       ; more text: nothing is done, and BASIC meets that text next
                ret     nz
mem_memini_size:
                push    hl
                inc     de
                push    de
                ld      a,(MEM_SLOT)
                or      a
                call    nz,mem_all_closed
                call    mem_ram_slot
                ld      (MEM_SLOT),a
                pop     de                      ; D = the pages
                ld      a,d
                cp      MEM_FIRST + 1
                jr      c,mem_memini_none
                dec     a
                ld      h,a                     ; is there RAM, at the last page and at the first?
                ld      l,0
                ld      e,d
                push    de
                call    mem_put
                call    mem_get
                pop     de
                cp      d
                jr      nz,mem_memini_none
                ld      hl,MEM_FILES + $200
mem_memini_clear:
                dec     hl
                ld      e,0
                push    de
                call    mem_put
                pop     de
                ld      a,h
                or      l
                jr      nz,mem_memini_clear
                ld      e,d
                push    de
                call    mem_put                 ; the number of pages
                call    mem_get
                pop     de
                cp      d
                jr      nz,mem_memini_none
                sub     MEM_FIRST
                ld      h,a
                ld      l,0
                ld      de,mem_text_allocated
                jr      mem_memini_say
mem_memini_none:
                xor     a
                ld      (MEM_SLOT),a
                ld      de,mem_text_none
                jr      mem_memini_text
mem_memini_say:
                push    de
                call    mem_number
                pop     de
mem_memini_text:
                call    mem_text
                ld      a,3                     ; a string has been printed
                ld      (VALTYP),a
                pop     hl
                or      a
                ret

mem_text_allocated:
                db      " bytes allocated",0
mem_text_free:
                db      " bytes free",0
mem_text_none:
                db      "No RAM disk",0

; CALL MFILES: the names, and the room that is left
mem_mfiles:
                push    hl
                call    mem_exists
                ld      ix,BAS_CRDONZ
                call    bas_main
                ld      hl,MEM_FILES
                ld      c,0                     ; no name seen yet
mem_mfiles_next:
                push    bc
                call    mem_get
                pop     bc
                or      a
                jr      z,mem_mfiles_none
                push    hl
                ld      a,c
                or      a
                jr      z,mem_mfiles_name
                ld      a,(LINLEN)              ; do a blank and 12 columns fit?
                ld      b,a
                ld      a,(TTYPOS)
                or      a
                jr      z,mem_mfiles_name       ; the row before was just full
                add     a,12
                cp      b
                ld      a,' '
                jr      c,mem_mfiles_blank
                ld      ix,BAS_CRDONZ
                call    bas_main
                jr      mem_mfiles_name
mem_mfiles_blank:
                call    mem_out
mem_mfiles_name:
                pop     hl
                push    hl
                ld      b,11
mem_mfiles_char:
                push    bc
                call    mem_get
                inc     hl
                pop     bc
                push    af
                ld      c,a
                ld      a,b
                cp      3
                jr      nz,mem_mfiles_letter
                ld      a,c
                cp      ' '
                jr      z,mem_mfiles_point      ; no extension: a blank for the point
                ld      a,'.'
mem_mfiles_point:
                call    mem_out
mem_mfiles_letter:
                pop     af
                call    mem_out
                djnz    mem_mfiles_char
                pop     hl
                ld      c,1
mem_mfiles_none:
                call    mem_next_file
                jr      nc,mem_mfiles_next
                ld      a,c
                or      a
                jr      z,mem_not_found
                ld      ix,BAS_CRDONZ
                call    bas_main
                call    mem_room
                ld      de,mem_text_free
                jp      mem_memini_say

mem_not_found:
                ld      e,53
                db      $01                     ; LD BC,nn: skips the next LD E
mem_is_open:
                ld      e,64
                db      $01
mem_bad_name:
                ld      e,56
                jp      bas_error

; CALL MKILL("name")
mem_mkill:
                call    mem_name
                call    mem_name_end
                push    hl
                ld      de,FILNAM
                call    mem_find_closed
                push    hl
                call    mem_free_pages
                pop     hl
                ld      e,0
                call    mem_put
                pop     hl
                or      a
                ret

; CALL MNAME("name" AS "name")
mem_mname:
                call    mem_name
                push    hl
                ld      de,FILNAM
                call    mem_find_closed
                ex      (sp),hl                 ; [the file]
                ld      a,(hl)
                cp      'A'
                jp      nz,bas_syntax
                call    bas_next
                cp      'S'
                jp      nz,bas_syntax
                call    bas_next
                call    mem_name_text
                call    mem_name_end
                ex      (sp),hl
                push    hl
                ld      de,FILNAM
                call    mem_find
                ld      e,65                    ; File already exists
                jp      nc,bas_error
                pop     hl
                call    mem_put_name
                pop     hl
                or      a
                ret

; ")" at HL: HL behind it
mem_name_end:
                ld      a,(hl)
                cp      ')'
                jp      nz,bas_syntax
                jp      bas_next

; "(" and a file's name at HL: the name in FILNAM, HL behind the expression
mem_name:
                cp      '('
                jp      nz,bas_syntax
                call    mem_exists
                call    bas_next
mem_name_text:
                ld      ix,BAS_NAMFIL           ; D = the device
                call    bas_main
                push    hl
                ld      a,d
                sub     9
                cp      $FC - 9
                jr      nc,mem_name_drive
                ld      a,$FF                   ; a cartridge's or ours
                call    mem_device
                jp      c,mem_bad_name
                jr      mem_name_ok
mem_name_drive:                                 ; that is also what a name without a device has: no colon in it
                ld      hl,(DAC + 2)
                ld      b,(hl)
                inc     hl
                ld      e,(hl)
                inc     hl
                ld      d,(hl)
mem_name_char:
                ld      a,(de)
                inc     de
                cp      ':'
                jp      z,mem_bad_name
                djnz    mem_name_char
mem_name_ok:
                pop     hl
mem_upcase:                                     ; the name in FILNAM in capitals; HL is kept
                push    hl
                ld      hl,FILNAM
                ld      b,11
mem_upcase_char:
                ld      a,(hl)
                cp      'a'
                jr      c,mem_upcase_next
                cp      'z' + 1
                jr      nc,mem_upcase_next
                sub     $20
                ld      (hl),a
mem_upcase_next:
                inc     hl
                djnz    mem_upcase_char
                pop     hl
                ret

; HL = the text of error E when it is one of the RAM disk's: CF = 1. It is a copy in the end of BUF, for the main ROM to print, as a
; disk ROM has its own there, which come first. Otherwise HL and DE are kept. Evidence: evidence/ramdiskplace_probe.out.
mem_error_text:
                push    hl
                push    de
                ld      hl,mem_errors
mem_error_try:
                ld      a,(hl)
                inc     hl
                or      a
                jr      z,mem_error_end         ; CF = 0
                cp      e
                jr      z,mem_error_char
mem_error_skip:
                ld      a,(hl)
                inc     hl
                or      a
                jr      nz,mem_error_skip
                jr      mem_error_try
mem_error_char:
                ld      de,BUF + $A6
mem_error_copy:
                ld      a,(hl)
                ld      (de),a
                inc     hl
                inc     de
                or      a
                jr      nz,mem_error_copy
                pop     de
                pop     hl
                ld      hl,BUF + $A6
                scf
                ret
mem_error_end:
                pop     de
                pop     hl
                ret
mem_errors:
                db      61,"Bad file mode",0
                db      64,"File still open",0
                db      65,"File already exists",0
                db      66,"RAM disk full",0
                db      67,"Too many files",0
                db      70,"RAM disk offline",0
                db      0

; Is there a RAM disk? Error 70 if not. HL, A and DE are kept
mem_exists:
                push    af
                ld      a,(MEM_SLOT)
                or      a
                jr      z,mem_offline
                pop     af
                ret
mem_offline:
                ld      e,70
                jp      bas_error

; The slot of the RAM: A = page 3's, + $40
mem_ram_slot:
                in      a,(PSL_STAT)
                rlca
                rlca
                and     3
                ld      e,a
                ld      d,0
                ld      hl,EXPTBL
                add     hl,de
                ld      a,(hl)
                and     $80
                jr      z,mem_ram_primary
                ld      hl,SLTTBL
                add     hl,de
                ld      a,(hl)                  ; page 3's subslot is in bits 7 and 6
                rrca
                rrca
                rrca
                rrca
                and     $0C
                or      $80
mem_ram_primary:
                or      e
                or      $40
                ret

; A = the RAM disk's byte at HL. Changes: BC, DE, IX
mem_get:
                ld      ix,$000C                ; RDSLT
                jr      mem_slot
; the RAM disk's byte at HL := E. Changes: AF, BC, D, IX
mem_put:
                ld      ix,$0014                ; WRSLT
mem_slot:
                ld      a,(MEM_SLOT)
                and     $BF
                jp      bas_main

; HL = the next file's 16 bytes; CF = 1: that was the last. Changes: A, DE
mem_next_file:
                ld      de,16
                add     hl,de
                ld      a,h
                cp      (high MEM_FILES) + 2
                ccf
                ret

; The file with the name at DE: HL = its 16 bytes, CF = 0; CF = 1: there is none
mem_find:
                ld      hl,MEM_FILES
mem_find_file:
                push    hl
                push    de
                ld      b,11
mem_find_char:
                push    bc
                push    de
                call    mem_get
                pop     de
                pop     bc
                ex      de,hl
                cp      (hl)
                ex      de,hl
                jr      nz,mem_find_other
                inc     de
                inc     hl
                djnz    mem_find_char
                pop     de
                pop     hl
                or      a
                ret
mem_find_other:
                pop     de
                pop     hl
                push    de
                call    mem_next_file
                pop     de
                jr      nc,mem_find_file
                ret

; The same, and it has to be there and closed
mem_find_closed:
                call    mem_find
                jp      c,mem_not_found
mem_closed:
                call    mem_open_flag
                jp      nz,mem_is_open
                ret

; The open flag of the file at HL: A, NZ = open. HL is kept
mem_open_flag:
                push    hl
                ld      de,14
                add     hl,de
                call    mem_get
                pop     hl
                or      a
                ret

; File still open, if one is
mem_all_closed:
                ld      hl,MEM_FILES
mem_all_closed_next:
                call    mem_get
                or      a
                call    nz,mem_closed
                call    mem_next_file
                jr      nc,mem_all_closed_next
                ret

; The name in FILNAM goes to the file at HL. HL is kept
mem_put_name:
                push    hl
                ld      de,FILNAM
                ld      b,11
mem_put_name_char:
                push    bc
                push    de
                ld      a,(de)
                ld      e,a
                call    mem_put
                pop     de
                pop     bc
                inc     de
                inc     hl
                djnz    mem_put_name_char
                pop     hl
                ret

; The pages of the file at HL become free, and it is empty
mem_free_pages:
                ld      de,11
                add     hl,de
                call    mem_get
                push    af
                ld      b,4                     ; no first page, no length, closed
mem_free_entry:
                push    bc
                ld      e,0
                call    mem_put
                inc     hl
                pop     bc
                djnz    mem_free_entry
                pop     af
mem_free_page:
                or      a
                ret     z
                inc     a
                ret     z
                dec     a
                ld      l,a
                ld      h,0
                call    mem_get
                push    af
                ld      e,0
                call    mem_put
                pop     af
                jr      mem_free_page

; HL = how many bytes are free
mem_room:
                call    mem_pages
                ld      c,0
mem_room_next:
                push    bc
                call    mem_get
                pop     bc
                or      a
                jr      nz,mem_room_used
                inc     c
mem_room_used:
                inc     l
                djnz    mem_room_next
                ld      h,c
                ld      l,0
                ret

; B = the number of pages for files, HL = the first one's byte in page 0
mem_pages:
                ld      hl,0
                call    mem_get
                sub     MEM_FIRST
                ld      b,a
                ld      l,MEM_FIRST
                ret

mem_out:
                ld      ix,BAS_OUTDO
                jp      bas_main

; The text at DE, up to a 0, and a new line
mem_text:
                ld      a,(de)
                or      a
                inc     de
                jr      z,mem_text_end
                call    mem_out
                jr      mem_text
mem_text_end:
                ld      a,13
                call    mem_out
                ld      a,10
                jr      mem_out

; HL in decimal, as a string: H.FRET is called, as for a number that PRINT has
mem_number:
                ld      ix,FBUFFR
                ld      de,mem_powers
                ld      c,0                     ; no digit yet
mem_number_digit:
                ld      a,(de)
                inc     de
                push    de
                ld      b,a
                ld      a,(de)
                ld      d,b
                ld      e,a
                ld      a,'0' - 1
mem_number_count:
                inc     a
                or      a
                sbc     hl,de
                jr      nc,mem_number_count
                add     hl,de
                cp      '0'
                jr      nz,mem_number_print
                bit     0,e                     ; the last digit is always printed
                jr      nz,mem_number_print
                inc     c
                dec     c
                jr      z,mem_number_next
mem_number_print:
                ld      (ix+0),a
                inc     ix
                inc     c
mem_number_next:
                ld      a,e
                pop     de
                inc     de
                dec     a                       ; the power was 1
                jr      nz,mem_number_digit
                ld      de,FBUFFR
                push    de                      ; the string: its length and its place
                ld      b,c
                push    bc
                ld      hl,1
                add     hl,sp
                ld      (DAC + 2),hl
                ld      a,3
                ld      (VALTYP),a
                call    bas_frestr
                pop     bc
                pop     de
mem_number_char:
                ld      a,(de)
                inc     de
                call    mem_out
                djnz    mem_number_char
                ret
mem_powers:
                db      high 10000,low 10000,high 1000,low 1000,0,100,0,10,0,1

; What BASIC asks a device (basic/extdev.asm): A = $FF: is the name in PROCNM ours? CF = 1: no. Else A = the function,
; HL = the file's block, and B, C, D, E as the function has them
mem_device:
                inc     a
                jr      nz,mem_function
                ld      hl,PROCNM
                ld      de,mem_device_name
                ld      b,4
mem_device_char:
                ld      a,(de)
                cp      (hl)
                scf
                ret     nz
                inc     de
                inc     hl
                djnz    mem_device_char
                xor     a                       ; CF = 0, and its number is 0
                ret
mem_device_name:
                db      "MEM",0
mem_function:
                push    hl
                pop     iy
                ld      hl,mem_functions - 1
                add     a,l
                ld      l,a
                jr      nc,mem_function_go
                inc     h
mem_function_go:
                ld      a,(hl)
                inc     hl
                ld      h,(hl)
                ld      l,a
                jp      (hl)
mem_functions:
                dw      mem_open
                dw      mem_close
                dw      mem_bad_mode            ; GET and PUT
                dw      mem_write
                dw      mem_read
                dw      mem_loc
                dw      mem_lof
                dw      mem_eof
                dw      mem_fpos
                dw      mem_unread

mem_bad_mode:
                ld      e,61
                jp      bas_error

; The name is in FILNAM, E = the mode
mem_open:
                call    mem_exists
                ld      a,e
                cp      4
                ld      e,58                    ; Sequential I/O only
                jp      z,bas_error
                or      a
                jp      p,mem_open_mode
                ld      a,2                     ; a SAVE
mem_open_mode:
                push    af                      ; [the mode]
                call    mem_upcase
                ld      de,FILNAM
                call    mem_find
                jr      c,mem_open_new
                call    mem_open_flag
                ld      e,54                    ; File already open
                jp      nz,bas_error
                pop     af
                push    af
                cp      2
                jr      nz,mem_open_there
                push    hl
                call    mem_free_pages
                pop     hl
                jr      mem_open_there
mem_open_new:
                pop     af
                push    af
                cp      2
                jp      nz,mem_not_found
                ld      hl,MEM_FILES
mem_open_place:
                call    mem_get
                or      a
                jr      z,mem_open_placed
                call    mem_next_file
                jr      nc,mem_open_place
                ld      e,67                    ; Too many files
                jp      bas_error
mem_open_placed:
                call    mem_put_name            ; (a free place has no pages and no length)
mem_open_there:
                ld      (iy+1),l
                ld      (iy+2),h
                xor     a
                ld      (iy+3),a
                ld      (iy+5),a
                ld      (iy+6),a
                ld      (iy+7),a
                ld      (iy+8),a
                ld      de,14
                add     hl,de
                ld      e,1
                call    mem_put
                pop     af
                ld      (iy+0),a
                cp      8
                ret     nz
                dec     hl                      ; APPEND: at the end, with the last page in the buffer
                call    mem_get
                ld      (iy+5),a
                dec     hl
                call    mem_get
                ld      (iy+6),a
mem_open_last:
                call    mem_next_page
                jr      z,mem_open_load
                sub     2
                ld      (iy+7),a
                jr      mem_open_last
mem_open_load:
                ld      a,(iy+7)
                or      a
                ret     z                       ; an empty file
                jp      mem_load

; The page behind the one in the buffer: A, and HL = where that is written. Z: there is none
mem_next_page:
                ld      a,(iy+7)
                or      a
                jr      z,mem_next_first
                add     a,2
                ld      l,a
                ld      h,0
                call    mem_get
                inc     a
                ret     z
                dec     a
                ret
mem_next_first:
                ld      l,(iy+1)
                ld      h,(iy+2)
                ld      de,11
                add     hl,de
                call    mem_get
                or      a
                ret

; Page (IY+7) to the buffer
mem_load:
                call    mem_buffer
                jr      mem_copy
; and back
mem_store:
                call    mem_buffer
                ex      de,hl
; 256 bytes from HL to DE, one of them in the RAM disk. Its slot is page 3's, so pages 0 and 1 get that one while a few
; instructions on the stack copy. Changes: all but IY. Interrupts are off after it, as after RDSLT.
mem_copy:
                di
                exx
                in      a,(PSL_STAT)
                ld      c,a                     ; C = the slots as they are
                rlca
                rlca
                and     3
                ld      e,a
                ld      d,0
                ld      hl,EXPTBL
                add     hl,de
                ld      a,(SSL_REGS)
                ld      b,a
                ld      d,a                     ; without subslots this is a byte of RAM, and it is put back
                bit     7,(hl)
                jr      z,mem_copy_slot
                cpl
                ld      b,a                     ; B = the subslots as they are
                rlca
                rlca
                and     3
                call    mem_copy_pages
                ld      d,a                     ; D = the same with page 3's in pages 0 and 1
mem_copy_slot:
                ld      a,e
                ld      e,b
                ld      b,c
                call    mem_copy_pages
                ld      b,e
                ld      e,a                     ; E = the slots with page 3's in pages 0 and 1
                ld      hl,$C9A8                ; from the last to the first:
                push    hl                      ;       out ($A8),a / ret
                ld      h,$D3
                ld      l,c
                push    hl                      ;       ld a,C
                ld      hl,$3EFF
                push    hl
                ld      hl,$FF32
                push    hl                      ;       ld ($FFFF),a
                ld      h,b
                ld      l,$3E
                push    hl                      ;       ld a,B
                ld      hl,$B0ED
                push    hl                      ;       ldir
                ld      hl,$FFFF
                push    hl
                ld      hl,$3208
                push    hl                      ;       ex af,af' / ld ($FFFF),a
                ld      hl,$A8D3
                push    hl                      ;       out ($A8),a
                ld      ix,0
                add     ix,sp
                ld      a,d
                ex      af,af'
                ld      a,e
                exx
                ld      bc,256
                call    mem_copy_go
                ld      hl,9 * 2
                add     hl,sp
                ld      sp,hl
                ret
mem_copy_go:
                jp      (ix)
; A = B with slot A, 0 to 3, in pages 0 and 1. Changes: B, L
mem_copy_pages:
                ld      l,a
                add     a,a
                add     a,a
                add     a,l
                ld      l,a
                ld      a,b
                and     $F0
                or      l
                ret
; DE = the buffer, HL = the RAM disk's page
mem_buffer:
                push    iy
                pop     hl
                ld      de,9
                add     hl,de
                ex      de,hl
                ld      a,(iy+7)
                add     a,2
                ld      h,a
                ld      l,0
                ret

; HL = the place in the buffer the position is at
mem_place:
                push    iy
                pop     hl
                ld      e,(iy+6)
                ld      d,0
                add     hl,de
                ld      e,9
                add     hl,de
                ret

; The byte in C to the file
mem_write:
                push    bc
                ld      a,(iy+6)
                or      a
                call    z,mem_new_page
                call    mem_place
                pop     bc
                ld      (hl),c
                inc     (iy+6)
                ret     nz
                inc     (iy+5)
                jp      mem_store

; A free page behind the one in the buffer: Disk full if there is none
mem_new_page:
                call    mem_pages
mem_new_try:
                push    bc
                call    mem_get
                pop     bc
                or      a
                jr      z,mem_new_found
                inc     l
                djnz    mem_new_try
                ld      e,66
                jp      bas_error
mem_new_found:
                ld      e,$FF
                call    mem_put
                push    hl
                call    mem_next_page
                pop     de                      ; E = the new page
                call    mem_put
                ld      a,e
                sub     2
                ld      (iy+7),a
                ret

; A = the next byte of the file; CF = 1: the end
mem_read:
                ld      a,(iy+0)
                dec     a
                jr      nz,mem_read_end         ; a file for output has nothing to read
                call    mem_at_end
                jr      z,mem_read_end
                ld      a,(iy+6)
                or      a
                jr      nz,mem_read_byte
                bit     7,(iy+5)
                res     7,(iy+5)
                jr      nz,mem_read_byte        ; a byte given back: its page is here already
                call    mem_next_page
                sub     2
                ld      (iy+7),a
                call    mem_load
mem_read_byte:
                call    mem_place
                inc     (iy+6)
                jr      nz,mem_read_done
                inc     (iy+5)
mem_read_done:
                ld      a,(hl)
                or      a
                ret
mem_read_end:
                ld      a,$1A
                scf
                ret

; The byte read last is read again: its page is in the buffer still
mem_unread:
                ld      a,(iy+6)
                or      a
                jr      nz,mem_unread_low
                dec     (iy+5)
mem_unread_low:
                dec     (iy+6)
                ret     nz
                set     7,(iy+5)                ; the page's first byte: mem_read must not go on to the next page
                ret

mem_close:
                ld      a,(iy+0)
                dec     a
                jr      z,mem_close_entry
                ld      a,(iy+6)
                or      a
                call    nz,mem_store
                call    mem_length_place
                ld      e,(iy+6)
                call    mem_put
                inc     hl
                ld      e,(iy+5)
                call    mem_put
mem_close_entry:
                call    mem_length_place
                inc     hl
                inc     hl
                ld      e,0
                jp      mem_put

; HL = where the file's length is kept
mem_length_place:
                ld      l,(iy+1)
                ld      h,(iy+2)
                ld      de,12
                add     hl,de
                ret

; Z = the position is the file's length, DE
mem_at_end:
                call    mem_length_place
                call    mem_get
                push    af
                inc     hl
                call    mem_get
                ld      d,a
                pop     af
                ld      e,a
                cp      (iy+6)
                ret     nz
                ld      a,d
                cp      (iy+5)
                ret

mem_eof:
                ld      a,(iy+0)
                dec     a
                jp      nz,mem_bad_mode
                call    mem_at_end
                ld      hl,0
                jr      nz,mem_value
                dec     hl
                jr      mem_value
mem_fpos:
                call    mem_room
                jr      mem_value
mem_lof:                                        ; while it is written, that is the position
                ld      a,(iy+0)
                dec     a
                jr      nz,mem_loc
                call    mem_at_end
                ex      de,hl
                jr      mem_value
mem_loc:
                ld      h,(iy+5)
                res     7,h
                ld      l,(iy+6)
mem_value:
                ld      (DAC + 2),hl
                ld      a,2
                ld      (VALTYP),a
                ret
