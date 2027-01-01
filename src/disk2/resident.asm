; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; resident.asm -- the part of the DOS 2 kernel that stays in page 3. INIT (rom.asm) copies it there and fills in the operands named
; p_...: the slots and segments that are fixed from then on.
;
; The kernel's code runs in page 0 and its data lies in page 2, each in a segment of its own of the primary mapper. Only code in page 3
; may change those pages, so every way in, out and across is here: the function calls, the interrupt, calls to the BIOS, copies from
; and to the caller's memory, and the mapper support routines (Program Interface Specification 2.20, chapter 5).

        include "equates.inc"
        org RESIDENT

; --- the function calls, behind $F37D: C = the function, the other registers as it wants them ---
; Out: as the function gives them; A = the error, and Z set when there is none.
; A disk error routine may make calls: it runs on the kernel's stack already, and stays on it.
; dosfn, behind $F37A, is the same for MSXDOS2.SYS: a program's end and a disk error then go to its own two routines (KDSKVEC, KABVEC).
dosfn:  push af
        ld a,1
        jr bd_0
bdos:   push af
        xor a
bd_0:   ld (r_via),a
        pop af
        ld (r_sp),sp
        ld (r_ix),ix
        ld (r_iy),iy
        ld (r_bc),bc
        ld (r_de),de
        ld (r_hl),hl
        ld (r_a),a
        ld hl,(r_sp)
        ld de,KSTKLOW
        or a
        sbc hl,de
        jr c,bd_1
        ld a,h
        cp 2
        jr nc,bd_1
        ld a,(r_nest)           ; on the kernel's stack: MSXDOS2.SYS, or a disk error routine
        or a
        jr z,bd_3
        push ix
        push iy
        jr bd_2
bd_1:   ld sp,KSTACK
        xor a
        ld (r_nest),a
bd_3:   push ix
        push iy
        ld (r_sp1),sp           ; for a program's end
        ld hl,(r_sp)
        ld (r_sp0),hl
bd_2:
        call kenter
        ei
        call K_BDOS
        di
        call kexit
        ld bc,(r_bc)
        ld de,(r_de)
        ld hl,(r_hl)
        ld a,(r_a)
        ld ix,(r_ix)
        ld iy,(r_iy)
        ld sp,(r_sp)
        or a
        ei
        ret

; --- into the kernel's pages, and out of them ---
; kenter keeps the caller's slots; kset only selects the kernel's. Both are called with interrupts off or turn them off. Change AF.
kenter: di
        in a,(PSL)
        ld (sv_psl),a
        ld a,(SSL)
        cpl
        ld (sv_ssl),a
kset:   ld a,(sv_psl)
        and 0CCh                ; pages 0 and 2
p_psl:  or 0
        out (PSL),a
        ld a,(sv_ssl)
        and 0CCh
p_ssl:  or 0
p_wr1:  ld (SSL),a              ; three NOPs when the slot is not expanded
ksegs:
p_code: ld a,0
        out (MAP_P0),a
p_data: ld a,0
        out (MAP_P2),a
        ret

; The caller's slots and segments. Changes A, keeps the flags.
kexit:  ld a,(sv_ssl)
p_wr2:  ld (SSL),a
p_sl2:  ld (SLTTBL),a           ; the BIOS's copy of the register, for the RAM's slot: a driver looks there which slot it is in
        ld a,(sv_psl)
        out (PSL),a
usegs:  ld a,(seg0)
        out (MAP_P0),a
        ld a,(seg2)
        out (MAP_P2),a
        ret

; --- the interrupt, from $0038 of the kernel's page 0: the caller's own $0038 handles it ---
; Page 1 may hold a disk driver at that moment, so the slots go back to what they were, not to the kernel's.
r_int:  push af
        in a,(PSL)
        push af
        ld a,(SSL)
        cpl
        push af
        call kexit
        call 0038h
        di
ri_x:   pop af
p_wr4:  ld (SSL),a
p_sl4:  ld (SLTTBL),a           ; what the interrupt ran can have changed it
        pop af
        out (PSL),a
        call ksegs
        pop af
        ei
        ret

; --- behind $F24F: a disk driver with one mechanism for two drives calls it, in a routine of its own, when the disk of the other drive
; is wanted next. As on 2.20 it goes back to the caller of that routine (evidence/dos2k_second_hbf700p.out). Keeps the registers ---
prompt: inc sp
        inc sp
        push af
        push bc
        push de
        push hl
        push ix
        push iy
        call pr_1
        ld a,(r_dio)            ; the caller's segments, when the driver had them
        or a
        call nz,usegs
        pop iy
        pop ix
        pop hl
        pop de
        pop bc
        pop af
        ret
pr_1:   push af
        di
        in a,(PSL)
        push af
        ld a,(SSL)
        cpl
        push af
        call kset
        call K_PROMPT
        di
        jr ri_x

; --- a disk error, for the program's routine behind DISKVECT (System Specification, 2.3.2): (e_regs) = its A, C, B, DE and A' ---
; Out: C = its answer.
r_derr: di
        call kexit
        ld hl,sv_psl            ; it may make calls of its own, which use these
        ld b,(resend - sv_psl) / 2
rd_1:   ld e,(hl)
        inc hl
        ld d,(hl)
        inc hl
        push de
        djnz rd_1
        ld hl,rd_back
        push hl
        ld de,(KDSKVEC)
        ld hl,(DISKVECT)
        call vector
        push de
        ld a,1
        ld (r_nest),a
        ld a,(e_regs + 5)
        ex af,af'
        ld a,(e_regs)
        ld bc,(e_regs + 1)
        ld de,(e_regs + 3)
        ei
        ret
rd_back:
        di
        xor a
        ld (r_nest),a
        ld hl,resend
        ld b,(resend - sv_psl) / 2
rd_2:   pop de
        dec hl
        ld (hl),d
        dec hl
        ld (hl),e
        djnz rd_2
        call kset
        ei
        ret

; --- a program end: A and B for the routine behind BREAKVECT, entered as if the outermost call were about to return (2.3.3) ---
r_abort:
        di
        ld c,a
        call kexit
        ld sp,(r_sp1)
        pop iy
        pop ix
        ld sp,(r_sp0)
        xor a
        ld (r_nest),a
        ld a,c
        ld (r_a),a              ; MSX-DOS 1 asks for it (dos1sys.asm, broken); function 65h does not give it
        ld de,(KABVEC)
        ld hl,(BREAKVECT)
        call vector
        push de
        ld a,c
        or a
        ei
        ret

; DE = the routine: the one DE names for MSXDOS2.SYS's own calls, else the one whose address is at HL. Changes AF.
vector: ld a,(r_via)
        or a
        ret nz
        ld e,(hl)
        inc hl
        ld d,(hl)
        ret

; --- a BIOS routine: IX = its address, registers as it wants them and as it gives them ---
bios:   push af
        call p0bios
        pop af
        ei
        call jpix
        di
        push af
        call kset
        pop af
        ei
        ret
jpix:   jp (ix)

; The caller's pages, with the main ROM in page 0. Interrupts are off on return. Changes AF.
p0bios: di
        call kexit
        push de
        ld de,(sv_psl)
        call p0rom
        pop de
        ret
; The main ROM in page 0. E and D = the primary and the secondary slot register now. Changes AF.
p0rom:  ld a,d
        and 0FCh
p_msub: or 0
p_wr3:  nop                     ; LD (SSL),A when the main ROM shares its primary slot with the RAM
        nop
        nop
        ld a,e
        and 0FCh
p_mpri: or 0
        out (PSL),a
        ret

; --- $0038 while page 0 is RAM: the main ROM's own handler ---
; It takes 8 bytes of the program's stack, as on 2.20, and has the end of the kernel's for the rest: ASCII's CHKDSK leaves no room for more, and
; a stack in page 0 or 1 can go away under the handler. On the kernel's stack it stays where it is, for a call can be under way.
userint:
        push af
        push hl
        push de
        ld hl,0
        add hl,sp
        ld de,BOUNCE
        or a
        sbc hl,de
        ld a,h
        add hl,de
        cp 2
        jr c,ui_1
        ld sp,INTSTK
ui_1:   push hl
        in a,(PSL)
        ld e,a
        ld a,(SSL)
        cpl
        ld d,a
        push de
        call p0rom
        call 0038h
        di
        pop de
        ld a,d
p_wr7:  ld (SSL),a
p_sl7:  ld (SLTTBL),a
        ld a,e
        out (PSL),a
        pop hl
        ld sp,hl
        pop de
        pop hl
        pop af
        ei
        ret

; --- behind $F368: this ROM in page 1. Changes nothing else ---
rompage1:
        push af
        push bc
        push de
        push hl
        ld a,(MASTER)
        ld h,40h
        call 0024h              ; ENASLT, the BIOS's or that of slots.asm
        pop hl
        pop de
        pop bc
        pop af
        ret

; --- the driver's entry with the caller's memory in the other pages ---
; In: BOUNCE = its AF, BC, DE, HL, its slot, the caller's slot in page 1, and the entry. Out: AF as the driver gives it. Changes the rest.
; On a turbo R every driver call runs on the Z80, as with 2.30 and 2.31 (evidence/trbasiccpu.out).
dio:    call drz80
        call dio_z
        push af
        call drback
        pop af
        ret
; Before a driver call and after it: the Z80, and the processor from before. Only on a turbo R: there the start makes a NOP of the first RET of
; both. Interrupts are on afterwards. Changes AF and IX.
drz80:
p_cpu1: ret
        ld ix,GETCPU
        call bios
        ld (r_cpu),a
        xor a
        jr setcpu
drback:
p_cpu2: ret
        ld a,(r_cpu)            ; without bit 7: the light stays as it is
setcpu: ld ix,CHGCPU
        jp bios
dio_z:  di
        call kexit
        ld a,(BOUNCE + 8)
        push af
        ld h,40h
        call 0024h              ; ENASLT, the BIOS's or that of slots.asm
        pop hl
        push hl
        pop iy                  ; its slot in the high byte
        ld hl,(BOUNCE)
        push hl
        pop af
        ld bc,(BOUNCE + 2)
        ld de,(BOUNCE + 4)
        ld hl,(BOUNCE + 6)
        ei
        ld ix,(BOUNCE + 10)
        push af
        ld a,1
        ld (r_dio),a
        pop af
        call jpix
        di
        push af
        xor a
        ld (r_dio),a
        ld (BOUNCE + 2),bc      ; B = the sectors that were not done
        ld a,(BOUNCE + 9)
        ld h,40h
        call 0024h
        call kset
        pop af
        ei
        ret

; --- B characters from HL, in page 3, to the BIOS routine IX ---
charout:
        call p0bios
        ei
co_lp:  ld a,(hl)
        push hl
        push bc
        push ix
        call jpix
        pop ix
        pop bc
        pop hl
        inc hl
        djnz co_lp
        di
        call kset
        ei
        ret

; --- LDIR with the caller's pages selected: one side is in page 3, the other anywhere in the caller's memory ---
umove:  di
        call kexit
        ei
        ldir
        di
        call kset
        ei
        ret

; --- for the disk drivers (System Specification, 3.1): LDIR with RAM in page 1, where the driver's ROM was. Keeps AF, IX and IY ---
xfer_r: push af
        in a,(PSL)
        push af
        ld a,(SSL)
        cpl
        push af
        call rampg1
        ldir
        pop af
p_wr6:  ld (SSL),a
        pop af
        out (PSL),a
        pop af
        ret
; The caller's slots, as sv_psl and sv_ssl have them: the slot of page 3 in page 2 as well. Changes AF, C, HL.
slot2:  ld hl,sv_psl
        call slot2_1
        inc hl                  ; sv_ssl
slot2_1: ld a,(hl)
        and 0C0h
        rrca
        rrca
        ld c,a
        ld a,(hl)
        and 0CFh
        or c
        ld (hl),a
        ret
; RAM in page 1. Changes AF.
rampg1: ld a,(SSL)
        cpl
        and 0F3h
p_x1s:  or 0
p_wr5:  ld (SSL),a
        in a,(PSL)
        and 0F3h
p_x1p:  or 0
        out (PSL),a
        ret

; --- the mapper support routines ---
; ALL_SEG and FRE_SEG are in the kernel's page 0, their table in its data segment. They run on the caller's stack.
allseg: push ix
        ld ix,K_ALLSEG
        jr segcall
freseg: push ix
        ld ix,K_FRESEG
segcall:
        push hl
        push de
        ld h,a
        call kenter
        ld a,h
        call jpix
        ld h,a
        call kexit
        ld a,h
        pop de
        pop hl
        pop ix
        ei
        ret

rd_seg: push hl
        res 6,h
        set 7,h
        di
        out (MAP_P2),a
        ld l,(hl)
        ld a,(seg2)
        out (MAP_P2),a
        ld a,l
        pop hl
        ret

wr_seg: push hl
        res 6,h
        set 7,h
        di
        out (MAP_P2),a
        ld (hl),e
        ld a,(seg2)
        out (MAP_P2),a
        pop hl
        ret

; CALLS: the segment and the address stand behind the call.
calls:  exx
        ex af,af'
        pop hl
        ld d,(hl)
        inc hl
        ld c,(hl)
        inc hl
        ld b,(hl)
        inc hl
        push hl
        ld h,b
        ld l,c
        jr segjump
; CAL_SEG: IYh = the segment, IX = the address.
cal_seg:
        exx
        ex af,af'
        push iy
        pop de
        push ix
        pop hl
segjump:
        ld a,h                  ; HL = the address, D = the segment
        rlca
        rlca
        and 3
        cp 3
        jr z,cs_go              ; page 3 is never switched
        ld c,a
        ld b,0
        push hl
        ld hl,seg0
        add hl,bc
        ld b,(hl)               ; B = the segment to put back
        ld (hl),d
        ld a,c
        add a,MAP_P0
        ld c,a
        out (c),d
        pop hl
        push bc
        ld de,cs_back
        push de
cs_go:  push hl
        exx
        ex af,af'
        ret
cs_back:
        exx
        ex af,af'
        pop de                  ; D = the segment, E = the port
        ld a,e
        sub MAP_P0
        ld c,a
        ld b,0
        ld hl,seg0
        add hl,bc
        ld (hl),d
        ld c,e
        out (c),d
        exx
        ex af,af'
        ret

put_ph: bit 7,h
        jr nz,put_hi
        bit 6,h
        jr nz,put_p1
put_p0: ld (seg0),a
        out (MAP_P0),a
        ret
put_hi: bit 6,h
        ret nz
put_p2: ld (seg2),a
        out (MAP_P2),a
        ret
put_p1: ld (seg1),a
        out (MAP_P0 + 1),a
put_p3: ret

get_ph: bit 7,h
        jr nz,get_hi
        bit 6,h
        jr nz,get_p1
get_p0: ld a,(seg0)
        ret
get_hi: bit 6,h
        jr nz,get_p3
get_p2: ld a,(seg2)
        ret
get_p1: ld a,(seg1)
        ret
get_p3: ld a,(seg3)
        ret

; --- EXTBIO: D = 4, the mapper support; anything else goes to who was there before ---
extbio: push af
        ld a,d
        cp 4
        jr nz,ext_on
        ld a,e
        dec a
        jr z,ext_1
        dec a
        jr z,ext_2
ext_on: pop af
        di
oldext: ds 5,0C9h               ; the hook as INIT found it
        ret
ext_1:  pop af                  ; the variable table
        di
        ld hl,(vartab)
        ld a,(hl)
        ret
ext_2:  pop af                  ; the jump table
        di
        ld hl,(vartab)
        ld b,(hl)
        inc hl
        ld a,(hl)
        inc hl
        ld c,(hl)
        ld hl,JUMPTAB
        ret

; --- the way to the kernel's own start: B = the number of segments, C = how many at the top it may not use ---
kstart: call kenter
        call K_INIT
        jp kexit

; --- for slots.asm: the registers from its cells, and to them ---
cf_rg:  ld hl,(cf_af)
        push hl
        pop af
        ld bc,(cf_bc)
        ld de,(cf_de)
        ld hl,(cf_hl)
        ret
cf_sv:  ld (cf_hl),hl
        ld (cf_bc),bc
        ld (cf_de),de
        push af
        pop hl
        ld (cf_af),hl
        ret
ei_ret: ei
        ret

no_err: ld c,2                  ; the disk error and abort routines while no program has set its own: abort,
        ret                     ; and back to the call;
no_vec: ret                     ; while BASIC runs this is RST 30h, the ROM's slot and h_abort (absw in common.asm)
        db 0,0,0
        ret
errvec: dw no_err
brkvec: dw no_vec

seg0:   db 3                    ; the segments the caller has in the pages, as PUT_Pn left them
seg1:   db 2
seg2:   db 1
seg3:   db 0
vartab: dw VARTOP - 8         ; one mapper
e_regs: ds 6
onechar: db 0                   ; a character on its way to or from a standard handle, or a length for the caller
r_sp0:  dw 0                    ; the stack pointer of the outermost call,
r_sp1:  dw 0                    ; where it has saved IY and IX
r_dio:  db 0                    ; 1: dio's driver is running
r_cpu:  db 0                    ; the processor from before a driver call
r_nest: db 0                    ; 1: a disk error routine is running
b_state:                        ; the start's (boot.asm): BASIC's stack pointer while the machine starts, 0 once MSXDOS2.SYS or MSXDOS.SYS runs,
        dw 0FFFFh               ; FFFFh in BASIC and while CALL SYSTEM tries;
b_himem:
        dw 0                    ; its HIMEM;
b_slots:
        dw 0                    ; the slot registers
; from here to resend: kept on the stack while a call is made from inside another
sv_psl: db 0
sv_ssl: db 0
r_sp:   dw 0
r_ix:   dw 0
r_iy:   dw 0
r_bc:   dw 0
r_de:   dw 0
r_hl:   dw 0
r_a:    db 0
r_via:  db 0                    ; 1: the call came through $F37A
resend:
cf_af:  dw 0                    ; the cells of slots.asm, in this order
cf_bc:  dw 0
cf_de:  dw 0
cf_hl:  dw 0
cf_slot:
        db 0
cf_pg:  db 0
cf_jp:  jp 0
reslast:

; What follows does not stay here. The start takes the addresses from it, and copies the jump table to its place.
v_bdos: dw bdos
v_ext:  dw extbio
v_err:  dw errvec
v_brk:  dw brkvec
v_start:
        dw kstart
v_xfer: dw xfer_r
v_ram1: dw rampg1
v_dosfn:
        dw dosfn
v_rom1: dw rompage1
v_prompt:
        dw prompt
jumps:  jp allseg
        jp freseg
        jp rd_seg
        jp wr_seg
        jp cal_seg
        jp calls
        jp put_ph
        jp get_ph
        jp put_p0
        jp get_p0
        jp put_p1
        jp get_p1
        jp put_p2
        jp get_p2
        jp put_p3
        jp get_p3
        end
