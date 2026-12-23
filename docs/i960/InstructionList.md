The following is the list of i960 instructions sorted by opcode. 
# Instruction List by Opcode
| Opcode | Instruction Type |  Mnemonic  |  Operands  | Page | Architecture Level | Modifies Condition Code | Uses Condition Code |
| ----    | ----            | ----       | ----       | ---- | ----               | ----                    | ----                |
| 0x08   |    CTRL          |  b         | targ       | 17-16 | Core | No | No |
| 0x09   |    CTRL          |  call      | targ       | 17-25 | Core | No | No |
| 0x0A   |    CTRL          |  ret       |            | 17-116 | Core | No | No |
| 0x0B   |    CTRL          |  bal       | targ       | 17-18 | Core | No | No |
| 0x10   |    CTRL          |  bno       | targ       | 17-22 | Core | No | Yes |
| 0x11   |    CTRL          |  bg        | targ       | 17-22 | Core | No | Yes |
| 0x12   |    CTRL          |  be        | targ       | 17-22 | Core | No | Yes |
| 0x13   |    CTRL          |  bge       | targ       | 17-22 | Core | No | Yes |
| 0x14   |    CTRL          |  bl        | targ       | 17-22 | Core | No | Yes |
| 0x15   |    CTRL          |  bne       | targ       | 17-22 | Core | No | Yes |
| 0x16   |    CTRL          |  ble       | targ       | 17-22 | Core | No | Yes |
| 0x17   |    CTRL          |  bo        | targ       | 17-22 | Core | No | Yes |
| 0x18   |    CTRL          |  faultno   |            | 17-69 | Core | No | Yes |
| 0x19   |    CTRL          |  faultg    |            | 17-69 | Core | No | Yes |
| 0x1A   |    CTRL          |  faulte    |            | 17-69 | Core | No | Yes |
| 0x1B   |    CTRL          |  faultge   |            | 17-69 | Core | No | Yes |
| 0x1C   |    CTRL          |  faultl    |            | 17-69 | Core | No | Yes |
| 0x1D   |    CTRL          |  faultne   |            | 17-69 | Core | No | Yes |
| 0x1E   |    CTRL          |  faultle   |            | 17-69 | Core | No | Yes |
| 0x1F   |    CTRL          |  faulto    |            | 17-69 | Core | No | Yes |
| 0x20   |    COBR          |  testno    | dst        | 17-153 | Core | No | Yes |
| 0x21   |    COBR          |  testg     | dst        | 17-153 | Core | No | Yes |
| 0x22   |    COBR          |  teste     | dst        | 17-153 | Core | No | Yes |
| 0x23   |    COBR          |  testge    | dst        | 17-153 | Core | No | Yes |
| 0x24   |    COBR          |  testl     | dst        | 17-153 | Core | No | Yes |
| 0x25   |    COBR          |  testne    | dst        | 17-153 | Core | No | Yes |
| 0x26   |    COBR          |  testle    | dst        | 17-153 | Core | No | Yes |
| 0x27   |    COBR          |  testo     | dst        | 17-153 | Core | No | Yes |
| 0x30   |    COBR          |  bbc       | bitpos,    src,    targ   | 17-20 | Core | Yes | No |
| 0x31   |    COBR          |  cmpobg    | src1,      src2,   targ   | 17-16 | Core | Yes | No |
| 0x32   |    COBR          |  cmpobe    | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x33   |    COBR          |  cmpobge   | src1 ,     src2,   targ   | 17-44 | Core | Yes | No |
| 0x34   |    COBR          |  cmpobl    | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x35   |    COBR          |  cmpobne   | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x36   |    COBR          |  cmpoble   | src1 ,     src2,   targ   | 17-44 | Core | Yes | No |
| 0x37   |    COBR          |  bbs       | bitpos,    src,    targ   | 17-20 | Core | Yes | No |
| 0x38   |    COBR          |  cmpibno   | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x39   |    COBR          |  cmpibg    | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x3A   |    COBR          |  cmpibe    | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x3B   |    COBR          |  cmpibge   | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x3C   |    COBR          |  cmpibl    | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x3D   |    COBR          |  cmpibne   | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x3E   |    COBR          |  cmpible   | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x3F   |    COBR          |  cmpibo    | src1,      src2,   targ   | 17-44 | Core | Yes | No |
| 0x80   |   MEM            | ldob       | src,      dst           | 17-75 | Core | No | No |
| 0x82   |   MEM            | stob       | src,      dst           | 17-139 | Core | No | No |
| 0x84   |   MEM            | bx         | targ                    | 17-16 | Core | No | No |
| 0x85   |   MEM            | balx       | targ,     dst           | 17-18 | Core | No | No |
| 0x86   |   MEM            | callx      | targ                    | 17-29 | Core | No | No |
| 0x88   |   MEM            | ldos       | src,      dst           | 17-75 | Core | No | No |
| 0x8A   |   MEM            | stos       | src,      dst           | 17-139 | Core | No | No |
| 0x8C   |   MEM            | lda        | src       dst           | 17-77 | Core | No | No |
| 0x90   |   MEM            | ld         | src,      dst           | 17-75 | Core | No | No |
| 0x92   |   MEM            | st         | src,      dst           | 17-139 | Core | No | No |
| 0x98   |   MEM            | ldl        | src,      dst           | 17-75 | Core | No | No |
| 0x9A   |   MEM            | stl        | src,      dst           | 17-139 | Core | No | No |
| 0xA0   |   MEM            | ldt        | src,      dst           | 17-75 | Core | No | No |
| 0xA2   |   MEM            | stt        | src,      dst           | 17-139 | Core | No | No |
| 0xB0   |   MEM            | ldq        | src,      dst           | 17-75 | Core | No | No |
| 0xB2   |   MEM            | stq        | src,      dst           | 17-139 | Core | No | No |
| 0xC0   |   MEM            | ldib       | src,      dst           | 17-75 | Core | No | No |
| 0xC2   |   MEM            | stib       | src,      dst           | 17-139 | Core | No | No |
| 0xC8   |   MEM            | ldis       | src,      dst           | 17-75 | Core | No | No |
| 0xCA   |   MEM            | stis       | src,      dst           | 17-139 | Core | No | No |
| 0x580  |   REG            | notbit     | bitpos,   src,    dst   | 17-106 | Core | No | No |
| 0x581  |   REG            | and        | src1,     src2,   dst   | 17-11 | Core | No | No |
| 0x582  |   REG            | andnot     | src1,     src2,   dst   | 17-11 | Core | No | No |
| 0x583  |   REG            | setbit     | bitpos,   src,    dst   | 17-130 | Core | No | No |
| 0x584  |   REG            | notand     | src1,     src2,   dst   | 17-105 | Core | No | No |
| 0x586  |   REG            | xor        | src1,     src2,   dst   | 17-157 | Core | No | No |
| 0x587  |   REG            | or         | src1,     src2,   dst   | 17-108 | Core | No | No |
| 0x588  |   REG            | nor        | src1,     src2,   dst   | 17-104 | Core | No | No |
| 0x589  |   REG            | xnor       | src1,     src2,   dst   | 17-157 | Core | No | No |
| 0x58A  |   REG            | not        | src,      dst           | 17-105 | Core | No | No |
| 0x58B  |   REG            | ornot      | src1,      src2,   dst   | 17-108 | Core | No | No |
| 0x58C  |   REG            | clrbit     | bitpos,    src,    dst   | 17-34 | Core | No | No |
| 0x58D  |   REG            | notor      | src1,      src2,   dst   | 17-107 | Core | No | No |
| 0x58E  |   REG            | nand       | src1,      src2,   dst   | 17-103 | Core | No | No |
| 0x58F  |   REG            | alterbit   | bitpos,    src,    dst   | 17-10 | Core | No | Yes |
| 0x590  |   REG            | addo       | src1,      src2,   dst   | 17-7 | Core | No | No |
| 0x591  |   REG            | addi       | src1,      src2,   dst   | 17-7 | Core | No | No |
| 0x592  |   REG            | subo       | src1,      src2,   dst   | 17-142 | Core | No | No |
| 0x593  |   REG            | subi       | src1,      src2,   dst   | 17-142 | Core | No | No |
| 0x598  |   REG            | shro       | len,       src,    dst   | 17-131 | Core | No | No |
| 0x59A  |   REG            | shrdi      | len,       src,    dst   | 17-131 | Core | No | No |
| 0x59B  |   REG            | shri       | len,       src,    dst   | 17-131 | Core | No | No |
| 0x59C  |   REG            | shlo       | len,       src,    dst   | 17-131 | Core | No | No |
| 0x59D  |   REG            | rotate     | len,       src,    dst   | 17-118 | Core | No | No |
| 0x59E  |   REG            | shli       | len,       src,    dst   | 17-131 | Core | No | No |
| 0x5A0  |   REG            | cmpo       | src1,      src2          | 17-35 | Core | Yes | No |
| 0x5A1  |   REG            | cmpi       | src1,      src2          | 17-35 | Core | Yes | No |
| 0x5A2  |   REG            | concmpo    | src1,      src2              | 17-47 | Core | Yes | No |
| 0x5A3  |   REG            | concmpi    | src1,      src2              | 17-47 | Core | Yes | No |
| 0x5A4  |   REG            | cmpinco    | src1 ,     src2,   dst       | 17-37 | Core | Yes | No |
| 0x5A5  |   REG            | cmpinci    | src1,      src2,   dst       | 17-37 | Core | Yes | No |
| 0x5A6  |   REG            | cmpdeco    | src1,      src2,   dst       | 17-36 | Core | Yes | No |
| 0x5A7  |   REG            | cmpdeci    | src1,      src2,   dst       | 17-36 | Core | Yes | No |
| 0x5AC  |   REG            | scanbyte   | src1,      src2               | 17-124 | Core | Yes | No |
| 0x5AE  |   REG            | chkbit     | bitpos,    src               | 17-31 | Core | Yes | No |
| 0x5B0  |   REG            | addc       | src1,      src2,   dst        | 17-6 | Core | Yes | Yes |
| 0x5B2  |   REG            | subc       | src1,      src2,   dst       | 17-141 | Core | Yes | Yes |
| 0x5CC  |   REG            | mov        | src,       dst               | 17-95 | Core | No | No |
| 0x5DC  |   REG            | movl       | src,       dst               | 17-95 | Core | No | No |
| 0x5EC  |   REG            | movt       | src,       dst               | 17-95 | Core | No | No |
| 0x5FC  |   REG            | movq       | src,       dst               | 17-95 | Core | No | No |
| 0x600  |   REG            | synmov     | dst,       src               | 17-148 | Core | Yes  | No |
| 0x601  |   REG            | synmovl    | dst,       src               | 17-148 | Core | Yes  | No |
| 0x602  |   REG            | synmovq    | dst,       src               | 17-148 | Core | Yes  | No |
| 0x603  |   REG            | cmpstr     | src1,      src2,   len       | 17-42 | Protected | Yes | No |
| 0x604  |   REG            | movqstr    | dst,       src,    len       | 17-96 | Protected | No | No |
| 0x605  |   REG            | movstr     | dst,       src,    len       | 17-99 | Protected | No | No |
| 0x610  |   REG            | atmod      | src,       mask,   src/dst   | 17-15 | Core | No | No |
| 0x612  |   REG            | atadd      | src/dst,   src,    dst       | 17-12 | Core | No | No |
| 0x613  |   REG            | inspacc    | src        dst               | 17-74 | Protected | No | No |
| 0x614  |   REG            | ldphy      | src,       dst               | 17-78 | Protected | No | No |
| 0x615  |   REG            | synld      | src,       dst               | 17-146 | Core | Yes | No |
| 0x617  |   REG            | fill       | dst        value   len       | 17-71 | Protected | No | No |
| 0x640  |   REG            | spanbit    |src,       dst               | 17-136 | Core | Yes | No |
| 0x641  |   REG            | scanbit    |src,       dst               | 17-123 | Core | Yes | No |
| 0x642  |   REG            | daddc      |  src1,      src2,   dst       | 17-58 | Numerics | Yes | Yes |
| 0x643  |   REG            | dsubc      | src1,      src2,   dst       | 17-63 | Numerics | Yes | Yes |
| 0x644  |   REG            | dmovt      | src,       dst               | 17-62 | Numerics | Yes | No |
| 0x645  |   REG            | modac      | mask,      src,    dst       | 17-89 | Core | No | No |
| 0x646  |   REG            | condrec    | src,       dst               | 17-48 | Protected | No | No |
| 0x650  |   REG            | modify     | mask,      src,    src/dst   | 17-91 | Core | No | No |
| 0x651  |   REG            | extract    | bitpos,    len,    src/dst   | 17-68 | Core | No | No |
| 0x654  |   REG            | modtc      | mask,      src,    dst       | 17-94 | Core | No | No |
| 0x655  |   REG            | modpc      | src,       mask,   src/dst   | 17-92 | Core | No | No |
| 0x656  |   REG            | receive    | src,       dst               | 17-109 | Protected | No | No |
| 0x660  |   REG            | calls      | targ                         | 17-27 | Core | No | No |
| 0x662  |   REG            | send       | dst,       src1,   src2      | 17-126 | Protected | No | No |
| 0x663  |   REG            | sendserv   | src                          | 17-128 | Protected | No | No |
| 0x664  |   REG            | resumprcs  | src                          | 17-115 | Protected | No | No |
| 0x665  |   REG            | schedprcs  | src                          | 17-125 | Protected | No | No |
| 0x666  |   REG            | saveprcs   |                              | 17-120 | Protected | No | No |
| 0x668  |   REG            | condwait   |  src                          | 17-50 | Protected | Yes | No |
| 0x669  |   REG            | wait       |  src                          | 17-155 | Protected | No | No |
| 0x66A  |   REG            | signal     |  dst                          | 17-133 | Protected | No | No |
| 0x66B  |   REG            | mark       |                           | 17-88 | Core | No | No |
| 0x66C  |   REG            | fmark      |                           | 17-73 | Core | No | No |
| 0x66D  |   REG            | flushreg   |                           | 17-72 | Core | No | No |
| 0x66F  |   REG            | syncf      |                           | 17-145 | Core | No | No |
| 0x670  |   REG            | emul       | src1,      src2,   dst    | 17-65 | Core | No | No |
| 0x671  |   REG            | ediv       | src1 ,     src2,   dst    | 17-64 | Core | No | No |
| 0x673  |   REG            | ldtime     | dst                       | 17-79 | Protected | No | No |
| 0x674  |   REG            | cvtir      | src,       dst            | 17-55 | Numerics | No | No |
| 0x675  |   REG            | cvtilr     | src,       dst            | 17-55 | Numerics | No | No |
| 0x676  |   REG            | scalerl    | src1,      src2,   dst    | 17-121 | Numerics | No | No |
| 0x677  |   REG            | scaler     | src1,      src2,   dst    | 17-121 | Numerics | No | No |
| 0x680  |   REG            | atanr      | src1,      src2,   dst    | 17-13 | Numerics | No | No |
| 0x681  |   REG            | logepr     | src1,      src2,   dst    | 17-82 | Numerics | No | No |
| 0x682  |   REG            | logr       | src1,      src2,   dst    | 17-85 | Numerics | No | No |
| 0x683  |   REG            | remr       | src1 ,     src2,   dst    | 17-112 | Numerics | No | No |
| 0x684  |   REG            | cmpor      | src1,      src2           | 17-38 | Numerics | Yes | No |
| 0x685  |   REG            | cmpr       | src1,      src2           | 17-40 | Numerics | Yes | No |
| 0x688  |   REG            | sqrtr      | src,       dst            | 17-137 | Numerics | No | No |
| 0x689  |   REG            | expr       | src,       dst            | 17-66 | Numerics | No | No |
| 0x68A  |   REG            | logbnr     | src,       dst            | 17-80 | Numerics | No | No |
| 0x68B  |   REG            | roundr     | src,       dst            | 17-119 | Numerics | No | No |
| 0x68C  |   REG            | sinr       | src,       dst            | 17-134 | Numerics | No | No |
| 0x68D  |   REG            | cosr       | src,       dst            | 17-52 | Numerics | No | No |
| 0x68E  |   REG            | tanr       | src,       dst            | 17-151 | Numerics | No | No |
| 0x68F  |   REG            | classr     | src                       | 17-32 | Numerics | No | No |
| 0x690  |   REG            | atanrl     | src1,      src2,   dst    | 17-13 | Numerics | No | No |
| 0x691  |   REG            | logeprl    | src1,      src2,   dst    | 17-82 | Numerics | No | No |
| 0x692  |   REG            | logrl      | src1,      src2,   dst    | 17-85 | Numerics | No | No |
| 0x693  |   REG            | remrl      | src1,      src2,   dst    | 17-112 | Numerics | No | No |
| 0x694  |   REG            | cmporl     | src1,      src2           | 17-38 | Numerics | Yes | No |
| 0x695  |   REG            | cmprl      | src1,      src2           | 17-40 | Numerics | Yes | No |
| 0x698  |   REG            | sqrtrl     | src,       dst            | 17-137 | Numerics | No | No |
| 0x699  |   REG            | exprl      | src,       dst            | 17-66 | Numerics | No | No |
| 0x69A  |   REG            | logbnrl    | src,       dst            | 17-80 | Numerics | No | No |
| 0x69B  |   REG            | roundrl    | src,       dst            | 17-119 | Numerics | No | No |
| 0x69C  |   REG            | sinrl      | src,       dst            | 17-134 | Numerics | No | No |
| 0x69D  |   REG            | cosrl      | src,       dst            | 17-52 | Numerics | No | No |
| 0x69E  |   REG            | tanrl      | src,       dst            | 17-151 | Numerics | No | No |
| 0x69F  |   REG            | classrl    | src                       | 17-32 | Numerics | No | No |
| 0x6C0  |   REG            | cvtri      | src,       dst            | 17-56 | Numerics | No | No |
| 0x6C1  |   REG            | cvtril     | src,       dst            | 17-56 | Numerics | No | No |
| 0x6C2  |   REG            | cvtzri     | src,       dst            | 17-56 | Numerics | No | No |
| 0x6C3  |   REG            | cvtzril    | src,       dst            | 17-56 | Numerics | No | No |
| 0x6C9  |   REG            | movr       | src,       dst            | 17-97 | Numerics | No | No |
| 0x6D9  |   REG            | movrl      | src,       dst            | 17-97 | Numerics | No | No |
| 0x6E1  |   REG            | movre      | src,       dst            | 17-97 | Numerics | No | No |
| 0x6E2  |   REG            | cpysre     | src1,      src2,   dst    | 17-54 | Numerics | No | No |
| 0x6E3  |   REG            | cpyrsre    | src1,      src2,   dst    | 17-54 | Numerics | No | No |
| 0x701  |   REG            | mulo       | src1,      src2,   dst    | 17-100 | Core | No | No |
| 0x708  |   REG            | remo       | src1,      src2,   dst    | 17-111 | Core | No | No |
| 0x70B  |   REG            | divo       | src1,      src2,   dst    | 17-59 | Core | No | No |
| 0x741  |   REG            | muli       | src1,      src2,   dst    | 17-100 | Core | No | No |
| 0x748  |   REG            | remi       | src1,      src2,   dst    | 17-111 | Core | No | No |
| 0x749  |   REG            | modi       | src1,      src2,   dst    | 17-90 | Core | No | No |
| 0x74B  |   REG            | divi       | src1,      src2,   dst    | 17-59 | Core | No | No |
| 0x78B  |   REG            | divr       | src1,      src2,   dst    | 17-60 | Numerics | No | No |
| 0x78C  |   REG            | mulr       | src1,      src2,   dst    | 17-101 | Numerics | No | No |
| 0x78D  |   REG            | subr       | src1,      src2,   dst    | 17-143 | Numerics | No | No |
| 0x78F  |   REG            | addr       | src1,      src2,   dst    | 17-8 | Numerics | No | No |
| 0x79B  |   REG            | divrl      | src1,      src2,   dst    | 17-60 | Numerics | No | No |
| 0x79C  |   REG            | mulrl      | src1,      src2,   dst    | 17-101 | Numerics | No | No |
| 0x79D  |   REG            | subrl      | src1,      src2,   dst    | 17-143 |  Numerics | No | No |
| 0x79F  |   REG            | addrl      | src1,      src2,   dst    | 17-8 | Numerics | No | No |

# Pseudo Instructions

| Opcode | Instruction Type |  Mnemonic  |  Operands  | Translates To | Architecture Level | 
| ----   | ----              | ----     |  ----      | ---- | ----               |
| N/A    | REG or MEM | ldconst | src, dest | See Description | Core |
| 0x10   |    CTRL          |  bf       | targ       | bno | Core |
| 0x17   |    CTRL          |  bt        | targ       | bo | Core |
| 0x18   |    CTRL          |  faultf   |            | faultno | Core |
| 0x1F   |    CTRL          |  faultt    |            | faulto | Core |
| 0x20   |    COBR          |  testf    | dst        | testno | Core |
| 0x27   |    COBR          |  testt     | dst        | testo | Core |

## f and t pseudo instructions
The suffix no and o are a little different than the other compare styles. Many operations which modify the condition code register will use 0b010 as true and 0b000 as false. So it is possible
to use `no` for a false check and `o` as a true check for various forms. This psuedo instruction only exists to make it easier to write easier to understand assembly code.

## ldconst

ldconst is a pseudo instruction which allows one to load a constant or symbol into a register. Here is a non-exhaustive list of conversions

| Constant Value | Resultant Expression | Notes | 
| ----               | ----                 | ----  |
| [0, 31]            | `mov ?constant, ?dest` |     |
| [32, 62]           | `addo 31, (- ?constant 31), ?dest` | |
| 64                 | `shlo 6, 1, ?dest` | Power of two |
| 128                | `shlo 7, 1, ?dest` | Power of two |
| 256                | `shlo 8, 1, ?dest` | Power of two |
| 512                | `shlo 9, 1, ?dest` | Power of two |
| remaining power of two numbers | `shlo (corresponding-power ?constant), 1, ?dest` | [10,31] |
| [-31, -1]          | `subo (abs ?constant), 0, ?dest` | take the absolute value of the constant to get the proper subtraction quotient |
| default            | `lda ?constant, ?dest` | It is up to the assembler or compiler to select the proper offset or displacement form |

From the gnu assembler perspective, the ldconst expression does not accept floating point numbers directly but the binary equivalent can be used safely for this.

## Instruction sequences and concepts

This section provides more information about various instruction sequences and concepts.

### ordinal32 * ordinal32 -> ordinal64

The extended multiply or `emul` instruction allows the multiplication of two 32-bit ordinals with the result being saved in a pair of
registers. This is one part of an action set to perform a 64-bit multiply.

### ordinal64 & ordinal64 -> ordinal64

Doing a 64-bit bitwise and is trivial:

```
and ?src1:lo, ?src2:lo, ?dest:lo
and ?src1:hi, ?src2:hi, ?dest:hi
```

Where `?src1`, `?src2`, and `?dest` are GPR pairs

NOTE: the same code is used for integer64 values as well

### ordinal64 | ordinal64 -> ordinal64

Doing a 64-bit bitwise or is trivial:

```
or ?src1:lo, ?src2:lo, ?dest:lo
or ?src1:hi, ?src2:hi, ?dest:hi
```

Where `?src1`, `?src2`, and `?dest` are GPR pairs

NOTE: the same code is used for integer64 values as well

### ordinal64 ^ ordinal64 -> ordinal64

Doing a 64-bit bitwise xor is trivial:

```
xor ?src1:lo, ?src2:lo, ?dest:lo
xor ?src1:hi, ?src2:hi, ?dest:hi
```

Where `?src1`, `?src2`, and `?dest` are GPR pairs

NOTE: the same code is used for integer64 values as well

### ~ordinal64 -> ordinal64

Doing a 64-bit bitwise not operation is trivial:

```
not ?src:lo, ?dest:lo
not ?src:hi, ?dest:hi
```

Where `?src`, and `?dest` are GPR pairs

NOTE: the same code is used for integer64 values as well

### ordinal64 + ordinal64 -> ordinal64

```
cmpo 1, 0 # clear the carry bit (bit 1) of the condition code in AC
addc ?src1:lo, ?src2:lo, ?dest:lo # add the lower halves together
addc ?src1:hi, ?src2:hi, ?dest:hi # add the upper halves together with the carry bit
```

Where `?src1`, `?src2`, and `?dest` are all register pairs

NOTE: this sequence applies to integer64 values as well


### ordinal64 - ordinal64 -> ordinal64

```
cmpo 0, 0 # set Bit 1 (carry bit) of the AC.cc to make sure that we cancel out the extra decrement
subc ?src1:lo, ?src2:lo, ?dest:lo # perform the subtract on the lower 32 bits
subc ?src1:hi, ?src2:hi, ?dest:hi # perform the subtract on the upper 32 bits
```
Where `?src1`, `?src2`, and `?dest` are all register pairs

NOTE: this sequence applies to integer64 as well

### ordinal64 * ordinal64 -> ordinal64

This taken from what gcc i960 generates using the karasuba algorithm and is destructive:
```
mulo ?a:hi, ?b:lo, ?a:hi
mulo ?b:hi, ?a:lo, ?b:hi
addo ?a:hi, ?b:hi, ?tmp
emul ?a:lo, ?b:lo, ?a
addo ?tmp, ?a:hi, ?a:hi
```

where `?a` and `?b` are register pairs. `?tmp` is a GPR.
In a less destructive way:

```
mulo ?a:hi, ?b:lo, ?t:lo
mulo ?b:hi, ?a:lo, ?t:hi
addo ?t:lo, ?t:hi, ?t2
emul ?a:lo, ?b:lo, ?t
addo ?t2, ?t:hi, ?t:hi
```

It requires an extra two registers but this form is non destructive



# Errata

- The manual lists movre as 0x6E9, this is wrong and has been fixed in this document to be the correct opcode of 0x6E1.
