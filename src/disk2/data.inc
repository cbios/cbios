; Copyright (c) 2026 Joost Yervante Damad
; SPDX-License-Identifier: BSD-2-Clause
;
; data.inc -- the kernel's data segment, in page 2. INIT clears it.

DATA      equ 8000h
fn        equ DATA + 0          ; the function being done
lasterr   equ DATA + 1          ; what function 65h gives
verify    equ DATA + 2          ; 0 or FFh
dtaptr    equ DATA + 4
x_ptr     equ DATA + 6          ; a transfer: the caller's address, bytes to go, bytes done
x_count   equ DATA + 8
x_done    equ DATA + 10
linepos   equ DATA + 12         ; the line read from CON: the next byte to give, bytes left
lineleft  equ DATA + 14
chst      equ DATA + 17         ; a string's last character: the flags of function 5Dh
w_dirs    equ DATA + 18         ; walk: 1: the last item of the path is a directory too
p_junk    equ DATA + 19         ; not 0: characters behind the path that cannot be in one
nokeyat   equ DATA + 30         ; JIFFY when the keyboard last had nothing
rd_spare  equ DATA + 16         ; a byte that is zero, for the RAM disk's sector 0
linebuf   equ DATA + 100h       ; 255 characters, CR, LF
LINEMAX   equ 255

; the console
rd_set    equ DATA + 20Fh       ; not 0: rd_over counts
rd_over   equ DATA + 210h       ; the redirection as 70h set it, FFh: as the handles 0 and 1 are
chsaved   equ DATA + 211h       ; a key that was read while looking for Ctrl-C and the like, or 0
prnecho   equ DATA + 212h       ; 1: Ctrl-P, the printer gets everything too
outcol    equ DATA + 213h       ; the column in a file or on the printer
le_max    equ DATA + 214h       ; the line editor: the most characters,
le_len    equ DATA + 215h       ; how many there are,
le_pos    equ DATA + 216h       ; the cursor among them,
le_ins    equ DATA + 217h       ; not 0: inserting,
le_col    equ DATA + 218h       ; the column on the screen where the line starts,
le_hist   equ DATA + 219h       ; 1: the line came from the list,
le_wide   equ DATA + 21Ah       ; columns before a change
h_len     equ DATA + 21Ch
h_pos     equ DATA + 21Eh
h_cur     equ DATA + 220h       ; that line's place in the list, and the next one's
h_nxt     equ DATA + 222h
level     equ DATA + 224h       ; how many processes deep
jo_all    equ DATA + 225h
e_size    equ DATA + 226h
dskchk    equ DATA + 227h
linepos2  equ DATA + 228h
io_sys    equ DATA + 22Fh       ; 2: the sector wanted belongs to a directory
x_run     equ DATA + 22Ah       ; sectors in one go,
x_left    equ DATA + 22Bh       ; how many are wanted,
x_sec     equ DATA + 22Ch       ; the first one
strbuf    equ DATA + 280h       ; a piece of a string for the screen

histbuf   equ DATA + 1000h      ; the lines typed before
bootbuf   equ DATA + 1100h      ; the boot sector
envname   equ bootbuf           ; no call needs both
envval    equ bootbuf + 256
jointab   equ DATA + 230h
cwdnam    equ DATA + 270h       ; one name of a current directory's path
cwdtxt    equ DATA + 1300h      ; per drive 64 bytes: the current directory's path, for when the disk may be another one
x_seen    equ DATA + 64         ; what "read sectors" found the drive as
asgtab    equ DATA + 80         ; per drive the one that is used for it
u_log     equ DATA + 88         ; the drive as the user named it
rd_n      equ DATA + 89         ; the segments of the RAM disk, 0: there is none
nbuf      equ DATA + 90         ; how many sector buffers
bufs      equ DATA + 92         ; the address of their headers, 8 bytes each: drive or 0, changed, sector, address, age, 1 = of the FAT
envbeg    equ DATA + 94         ; where the rest starts: from there up the environment, then per process that waits 64 bytes, the R_NUM of
                                ; each handle; from the segment's end down the sector buffers
MAXBUF    equ 21

handles   equ DATA + 300h       ; per handle the address of its record, or 0
HANDLES   equ 63
records   equ DATA + 430h       ; one per open file or device
RECSIZE   equ 31
R_DEV     equ 0                 ; DEV_...
R_STAT    equ 1                 ; as IOCTL 0 gives it
R_REFS    equ 2                 ; handles on it; 0: the record is free
R_NUM     equ 3                 ; its number, from 1
R_POS     equ 4                 ; 4 bytes: the file pointer
RECORDS   equ 63

; of a disk file: R_DEV = DEV_FILE, R_POS, and
DEV_FILE  equ 80h
R_DRV     equ 8                 ; the drive, 1 = A:
R_MODE    equ 9                 ; the open mode, of a device too
M_INHER   equ 2                 ; a child process gets the handle
R_SEC     equ 10                ; its directory entry: the sector,
R_OFF     equ 12                ; and the number there, 0-15
R_FLAG    equ 13                ; F_...
R_CNUM    equ 14                ; a cluster of the file: its place in the chain,
R_CLUS    equ 16                ; and its number, 0: not known
R_DIR     equ 18                ; the directory it is in
R_FIRST   equ 20                ; the first cluster and the size: every opened handle has its own, the entry gets them when it is ensured
R_SIZE    equ 22
R_ATTR    equ 26
R_VOLID   equ 27                ; 4 bytes: the disk it was opened on
F_MOD     equ 0                 ; written to since it was opened or ensured
F_DEAD    equ 1                 ; the file is gone

S_EOF     equ 6                 ; bits of R_STAT
S_ASCII   equ 5

; the drives: 32 bytes each, from A: on
drvtab    equ DATA + 0C00h
MAXDRV    equ 8
D_SLOT    equ 0                 ; its disk ROM
D_UNIT    equ 1                 ; the number there
D_OK      equ 2                 ; 0: what follows is not known, 2: the disk has to be looked at first
D_MEDIA   equ 3
D_SPC     equ 4                 ; sectors per cluster, and its logarithm
D_CSH     equ 5
D_FAT     equ 6                 ; the first sector of the FAT, which is the number of reserved ones
D_NFAT    equ 8
D_SPF     equ 9
D_ROOT    equ 10                ; the root directory's first sector,
D_RENT    equ 12                ; and entries
D_DATA    equ 14                ; cluster 2's first sector
D_MAXC    equ 16                ; the highest cluster
D_VOLID   equ 18                ; 4 bytes, FFh without one
D_CWD     equ 22                ; the current directory's cluster, 0: the root
D_TOTAL   equ 24
D_HINT    equ 26                ; no cluster below it is free
D_NUM     equ 28                ; 1 = A:
D_CALL    equ 29                ; the call in which the disk was last looked at
D_UNDEL   equ 30                ; not 0: the second FAT still has the chains of deleted files, as the boot sector's byte UNDELB says
UNDELB    equ 26h

curdrv    equ DATA + 32         ; 1 = A:
callno    equ DATA + 33
u_ptr     equ DATA + 34         ; the drive in use: IY, which a driver does not keep
curbuf    equ DATA + 36         ; the header of the buffer last given
bufclk    equ DATA + 38
io_sec    equ DATA + 40         ; a sector on its way: number, address, 0 or 1 = write, flags for an error
io_adr    equ DATA + 42
io_wr     equ DATA + 44
io_flg    equ DATA + 45
v_af      equ DATA + 46         ; registers for the driver
v_bc      equ DATA + 48
v_de      equ DATA + 50
v_hl      equ DATA + 52
v_page1   equ DATA + 54         ; the slot in page 1
io_drv    equ DATA + 55         ; the last transfer: its drive, and JIFFY then
io_time   equ DATA + 56
mt_path   equ DATA + 60         ; not 0: the call that looks at the disk has a path or a drive
mt_und    equ DATA + 58         ; UNDELB of a disk that is being looked at
u_cls     equ DATA + 59         ; the handle that is being closed, + 1, or 0
IO_FRESH  equ 21                ; for so many interrupts after it nobody can have changed the disk: the driver is not asked, as on 2.20
B_DRV     equ 0
B_DIRTY   equ 1
B_SEC     equ 2
B_ADR     equ 4
B_AGE     equ 6
B_FAT     equ 7                 ; bit 0: of the FAT, bit 1: of the FAT or a directory

p_dir     equ DATA + 112        ; a path: the directory's cluster,
p_flags   equ DATA + 114        ; the parse flags of function 5Bh,
p_dev     equ DATA + 115        ; the device it names, or FFh
p_drive   equ DATA + 116
p_def     equ DATA + 117        ; the drive of a path that names none
pat       equ DATA + 118        ; the last name, 11 characters
w_vol     equ DATA + 129        ; not 0: w_pat is a volume name
name2     equ DATA + 130        ; another one
d_dir     equ DATA + 142        ; a place in a directory: its cluster,
d_idx     equ DATA + 144        ; the entry's number,
d_clus    equ DATA + 146        ; the cluster that is in,
d_sec     equ DATA + 148        ; the sector
d_free    equ DATA + 150        ; a free entry met on the way, or FFFFh
s_attr    equ DATA + 152        ; what a search may find
c_attr    equ DATA + 153        ; what is to be created
w_drv     equ DATA + 154        ; for the whole path string: drive, directory, name
w_dir     equ DATA + 155
w_pat     equ DATA + 157
f_time    equ DATA + 168        ; the clock, for an entry
f_date    equ DATA + 170
t_clus    equ DATA + 172
t_cnt     equ DATA + 174
t_ent     equ DATA + 176        ; 32 bytes: an entry on its way
x_first   equ DATA + 208        ; a read or write: the file's first cluster, size, position
x_size    equ DATA + 210
x_pos     equ DATA + 214
x_n       equ DATA + 218        ; bytes in this sector
x_off     equ DATA + 220
x_wr      equ DATA + 222
x_need    equ DATA + 224
x_end     equ DATA + 226        ; the position behind a write
x_buf     equ DATA + 230        ; in the sector buffer
x_tail    equ DATA + 232        ; the file's last cluster
p_first   equ DATA + 234        ; in pathbuf: behind the drive,
p_last    equ DATA + 236        ; the last item,
p_cur     equ DATA + 238        ; and the item being looked up
p_items   equ DATA + 240        ; directories before the last item
d_off     equ DATA + 241        ; d_idx's place in its sector
d_fclus   equ DATA + 242        ; d_clus of d_free
e_sec     equ DATA + 244        ; the entry found: its sector,
e_off     equ DATA + 246        ; and the number there
o_mode    equ DATA + 247
m_sec     equ DATA + 248        ; e_sec and e_off of what is being moved
m_off     equ DATA + 250
u_new     equ DATA + 252        ; the caller's second string
u_own     equ DATA + 254        ; the handle's record that a call is about, or 0
fcb       equ DATA + 0E80h      ; a file control block from the caller, 37 bytes
fcbptr    equ fcb + 37          ; and where it is
fc_wr     equ fcb + 39          ; 0: read, 1: write, 2: write with zeros in front
fc_rec    equ fcb + 40          ; a record's number, 4 bytes
bk_cnt    equ fcb + 44          ; records wanted, and bytes
bk_want   equ fcb + 46
mu_n      equ fcb + 48
zg_n      equ fcb + 52
zg_any    equ fcb + 93          ; not 0: the size of fcbrec is that of its clusters
fm_ch     equ fcb + 94          ; formatting: the choice; the buffer's place and size
fm_adr    equ fcb + 95
fm_siz    equ fcb + 97
fc_any    equ fcb + 56          ; 0: a file was deleted or renamed
sn_drv    equ fcb + 57          ; the last search with a block: its drive, or 0; the extent; the place
sn_ext    equ fcb + 58
sn_pl     equ fcb + 59
fr_pl     equ fcb + 76          ; another place
fcbrec    equ DATA + 0BD8h      ; the block's file as a handle's record, not one of the table: R_NUM is 0
bootsav   equ DATA + 0F00h      ; per drive 32 bytes: the boot sector's from 0Bh on
pathbuf   equ DATA + 0D00h      ; a string or a file info block from the caller
pathout   equ DATA + 0E00h      ; a path is put together here, from the end
POUTEND   equ pathout + 96

segstat   equ DATA + 1500h      ; per mapper, in the variable table's order, 256 bytes: a segment's SEG_...
SEG_FREE  equ 0
SEG_SYS   equ 1
SEG_RAMD  equ 2                 ; of the RAM disk
SEG_USER  equ 3                 ; and more: + the process that took it
