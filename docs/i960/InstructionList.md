
# Instruction List by Opcode
| Opcode | Instruction Type |  Mnemonic  |  Operands  | Page |
| ----    | ----              | ----     |  ----        | ----  |
| 0x08   |    CTRL         |  b       |  targ                      | 17-16 |
| 0x09   |    CTRL         |  call    |  targ                      | 17-25 |
| 0x0A   |    CTRL         |  ret     |                            | 17-116 |
| 0x0B   |    CTRL         |  bal     |  targ                      | 17-18 |
| 0x10   |    CTRL         |  bno     |  targ                      | 17-22 |
| 0x11   |    CTRL         |  bg      |  targ                      | 17-22 |
| 0x12   |    CTRL         |  be      |  targ                      | 17-22 |
| 0x13   |    CTRL         |  bge     |  targ                      | 17-22 |
| 0x14   |    CTRL         |  bl      |  targ                      | 17-22 |
| 0x15   |    CTRL         |  bne     |  targ                      | 17-22 |
| 0x16   |    CTRL         |  ble     |  targ                      | 17-22 |
| 0x17   |    CTRL         |  bo      |  targ                      | 17-22 |
| 0x18   |    CTRL         |  faultno |                            | 17-69 |
| 0x19   |    CTRL         |  faultg  |                            | 17-69 |
| 0x1A   |    CTRL         |  faulte  |                            | 17-69 |
| 0x1B   |    CTRL         |  faultge |                            | 17-69 |
| 0x1C   |    CTRL         |  faultl  |                            | 17-69 |
| 0x1D   |    CTRL         |  faultne |                            | 17-69 |
| 0x1E   |    CTRL         |  faultle |                            | 17-69 |
| 0x1F   |    CTRL         |  faulto  |                            | 17-69 |
| 0x20   |    COBR         |  testno  |  dst                       | 17-153 |
| 0x21   |    COBR         |  testg   |  dst                       | 17-153 |
| 0x22   |    COBR         |  teste   |  dst                       | 17-153 |
| 0x23   |    COBR         |  testge  |  dst                       | 17-153 |
| 0x24   |    COBR         |  testl   |  dst                       | 17-153 |
| 0x25   |    COBR         |  testne  |  dst                       | 17-153 |
| 0x26   |    COBR         |  testle  |  dst                       | 17-153 |
| 0x27   |    COBR         |  testo   |  dst                       | 17-153 |
| 0x30   |    COBR         |  bbc     |  bitpos,    src,    targ   | 17-20 |
| 0x31   |    COBR         |  cmpobg  |  src1,      src2,   targ   | 17-16 |
| 0x32   |    COBR         |  cmpobe  |  src1,      src2,   targ   | 17-44 |
| 0x33   |    COBR         |  cmpobge |  src1 ,     src2,   targ   | 17-44 |
| 0x34   |    COBR         |  cmpobl  |  src1,      src2,   targ   | 17-44 |
| 0x35   |    COBR         |  cmpobne |  src1,      src2,   targ   | 17-44 |
| 0x36   |    COBR         |  cmpoble |  src1 ,     src2,   targ   | 17-44 |
| 0x37   |    COBR         |  bbs     |  bitpos,    src,    targ   | 17-20 |
| 0x38   |    COBR         |  cmpibno |  src1,      src2,   targ   | 17-44 |
| 0x39   |    COBR         |  cmpibg  |  src1,      src2,   targ   | 17-44 |
| 0x3A   |    COBR         |  cmpibe  |  src1,      src2,   targ   | 17-44 |
| 0x3B   |    COBR         |  cmpibge |  srcl,      src2,   targ   | 17-44 |
| 0x3C   |    COBR         |  cmpibl  |  src1,      src2,   targ   | 17-44 |
| 0x3D   |    COBR         |  cmpibne |  src1,      src2,   targ   | 17-44 |
| 0x3E   |    COBR         |  cmpible |  src1,      src2,   targ   | 17-44 |
| 0x3F   |    COBR         |  cmpibo  |  src1,      src2,   targ   | 17-44 |
| 0x80   |   MEM          | ldob      |  src,      dst           | 17-75 |
| 0x82   |   MEM          | stob      |  src,      dst           | 17-139 |
| 0x84   |   MEM          | bx        |  targ                    | 17-16 |
| 0x85   |   MEM          | balx      |  targ,     dst           | 17-18 |
| 0x86   |   MEM          | calix     |  targ                    | 17-29 |
| 0x88   |   MEM          | Idos      |  src,      dst           | 17-75 |
| 0x8A   |   MEM          | stos      |  src,      dst           | 17-139 |
| 0x8C   |   MEM          | lda       |  src       dst           | 17-77 |
| 0x90   |   MEM          | ld        |  src,      dst           | 17-75 |
| 0x92   |   MEM          | st        |  src,      dst           | 17-139 |
| 0x98   |   MEM          | ldl       |  src,      dst           | 17-75 |
| 0x9A   |   MEM          | stl       |  src,      dst           | 17-139 |
| 0xAO   |   MEM          | ldt       |  src,      dst           | 17-75 |
| 0xA2   |   MEM          | stt       |  src,      dst           | 17-139 |
| 0xBO   |   MEM          | ldq       |  src,      dst           | 17-75 |
| 0xB2   |   MEM          | stq       |  src,      dst           | 17-139 |
| 0xCO   |   MEM          | ldib      |  src,      dst           | 17-75 |
| 0xC2   |   MEM          | stib      |  src,      dst           | 17-139 |
| 0xC8   |   MEM          | ldis      |  src,      dst           | 17-75 |
| 0xCA   |   MEM          | stis      |  src,      dst           | 17-139 |
| 0x580  |   REG          | notbit    |  bitpos,   src,    dst   | 17-106 |
| 0x581  |   REG          | and       |  srcl,     src2,   dst   | 17-11 |
| 0x582  |   REG          | andnot    | srcl,     src2,   dst   | 17-11 |
| 0x583  |   REG          | setbit    |  bitpos,   src,    dst   | 17-130 |
| 0x584  |   REG          | notand    |  srcl,     src2,   dst   | 17-105 |
| 0x586  |   REG          | xor       |  srcl,     src2,   dst   | 17-157 |
| 0x587  |   REG          | or        |  srcl,     src2,   dst   | 17-108 |
| 0x588  |   REG          | nor       |  srcl,     src2,   dst   | 17-104 |
| 0x589  |   REG          | xnor      |  srcl,     src2,   dst   | 17-157 |
| 0x58A  |   REG          | not       |  src,      dst           | 17-105 |
| 0x58B  |   REG          | ornot     |src1,      src2,   dst   | 17-108 |
| 0x58C  |   REG          | clrbit    | bitpos,    src,    dst   | 17-34 |
| 0x58D  |   REG          | notor     | src1,      src2,   dst   | 17-107 |
| 0x58E  |   REG          | nand      | src1,      src2,   dst   | 17-103 |
| 0x58F  |   REG          | alterbit  | bitpos,    src,    dst   | 17-10 |
| 0x590  |   REG          | addo      | src1,      src2,   dst   | 17-7 |
| 0x591  |   REG          | addi      | src1,      src2,   dst   | 17-7 |
| 0x592  |   REG          | subo      | src1,      src2,   dst   | 17-142 |
| 0x593  |   REG          | subi      | src1,      src2,   dst   | 17-142 |
| 0x598  |   REG          | shro      | len,       src,    dst   | 17-131 |
| 0x59A  |   REG          | shrdi     | len,       src,    dst   | 17-131 |
| 0x59B  |   REG          | shri      | len,       src,    dst   | 17-131 |
| 0x59C  |   REG          | shlo      | len,       src,    dst   | 17-131 |
| 0x59D  |   REG          | rotate    | len,       src,    dst   | 17-118 |
| 0x59E  |   REG          | shli      | len,       src,    dst   | 17-131 |
| 0x5AO  |   REG          | cmpo      | src1,      src2          | 17-35 |
| 0x5A1  |   REG          | cmpi      | src1,      src2          | 17-35 |
| 0x5A2  |   REG          | concmpo   | src1,      src2              | 17-47 |
| 0x5A3  |   REG          | concmpi   | src1,      src2              | 17-47 |
| 0x5A4  |   REG          | cmpinco   | src1 ,     src2,   dst       | 17-37 |
| 0x5A5  |   REG          | cmpinci   | src1,      src2,   dst       | 17-37 |
| 0x5A6  |   REG          | cmpdeco   | src1,      src2,   dst       | 17-36 |
| 0x5A7  |   REG          | cmpdeci   | src1,      src2,   dst       | 17-36 |
| 0x5AC  |   REG          | scanbyte  |src1,      src2              | 17-124 |
| 0x5AE  |   REG          | chkbit    | bitpos,    src               | 17-31 |
| 0x5BO  |   REG          | addc      | src1,     src2,   dst       | 17-6 |
| 0x5B2  |   REG          | subc      | src1,      src2,   dst       | 17-141 |
| 0x5CC  |   REG          | mov       | src,       dst               | 17-95 |
| 0x5DC  |   REG          | movl      | src,       dst               | 17-95 |
| 0x5EC  |   REG          | movt      | src,       dst               | 17-95 |
| 0x5FC  |   REG          | movq      | src,       dst               | 17-95 |
| 0x600  |   REG          | synmov    | dst,       src               | 17-148 |
| 0x601  |   REG          | synmovl   | dst,       src               | 17-148 |
| 0x602  |   REG          | synmovq   | dst,       src               | 17-148 |
| 0x603  |   REG          | cmpstr    | src1,      src2,   len       | 17-42 |
| 0x604  |   REG          | movqstr   | dst,       src,    len       | 17-96 |
| 0x605  |   REG          | movstr    | dst,       src,    len       | 17-99 |
| 0x610  |   REG          | atmod     | src,       mask,   src/dst   | 17-15 |
| 0x612  |   REG          | atadd     | src/dst,   src,    dst       | 17-12 |
| 0x613  |   REG          | inspacc   | src        dst               | 17-74 |
| 0x614  |   REG          | ldphy     | src,       dst               | 17-78 |
| 0x615  |   REG          | synld     | src,       dst               | 17-146 |
| 0x617  |   REG          | fill      | dst        value   len       | 17-71 |
| 0x640  |   REG          | spanbit   |src,       dst               | 17-136 |
| 0x641  |   REG          | scanbit   |src,       dst               | 17-123 |
| 0x642  |   REG          | daddc     |  src1,      src2,   dst       | 17-58 |
| 0x643  |   REG        | dsubc       | src1,      src2,   dst       | 17-63 |
| 0x644  |   REG        | dmovt       | src,       dst               | 17-62 |
| 0x645  |   REG        | modac       | mask,      src,    dst       | 17-89 |
| 0x646  |   REG        | condrec     | src,       dst               | 17-48 |
| 0x650  |   REG        | modify      | mask,      src,    src/dst   | 17-91 |
| 0x651  |   REG        | extract     | bitpos,    len,    src/dst   | 17-68 |
| 0x654  |   REG        | modtc       | mask,      src,    dst       | 17-94 |
| 0x655  |   REG        | modpc       | src,       mask,   src/dst   | 17-92 |
| 0x656  |   REG        | receive     | src,       dst               | 17-109 |
| 0x660  |   REG        | calls       | targ                         | 17-27 |
| 0x662  |   REG        | send        | dst,       src1,   src2      | 17-126 |
| 0x663  |   REG        | sendserv    | src                          | 17-128 |
| 0x664  |   REG        | resumprcs   | src                          | 17-115 |
| 0x665  |   REG        | schedprcs   | src                          | 17-125 |
| 0x666  |   REG        | saveprcs   |                              | 17-120 |
| 0x668  |   REG        | condwait |  src                          | 17-50 |
| 0x669  |   REG        | wait     |  src                          | 17-155 |
| 0x66A  |   REG        | signal   |  dst                          | 17-133 |
| 0x66B  |   REG        | mark     |                           | 17-88 |
| 0x66C  |   REG        | fmark    |                           | 17-73 |
| 0x66D  |   REG        | flushreg |                           | 17-72 |
| 0x66F  |   REG        | syncf    |                           | 17-145 |
| 0x670  |   REG        | ernul    | src1,      src2,   dst    | 17-65 |
| 0x671  |   REG        | ediv     | src1 ,     src2,   dst    | 17-64 |
| 0x673  |   REG        | Idtime   | dst                       | 17-79 |
| 0x674  |   REG        | cvtir    | src,       dst            | 17-55 |
| 0x675  |   REG        | cvtilr   | src,       dst            | 17-55 |
| 0x676  |   REG        | scalerl  | src1,      src2,   dst    | 17-121 |
| 0x677  |   REG        | scaler   | src1,      src2,   dst    | 17-121 |
| 0x680  |   REG        | atanr    | src1,      src2,   dst    | 17-13 |
| 0x681  |   REG        | logepr   | src1,      src2,   dst    | 17-82 |
| 0x682  |   REG        | logr     | src1,      src2,   dst    | 17-85 |
| 0x683  |   REG        | remr     | src1 ,     src2,   dst    | 17-112 |
| 0x684  |   REG        | cmpor    | src1,      src2           | 17-38 |
| 0x685  |   REG        | cmpr     | src1,      src2           | 17-40 |
| 0x688  |   REG        | sqrtr    | src,       dst            | 17-137 |
| 0x689  |   REG        | expr     | src,       dst            | 17-66 |
| 0x68A  |   REG        | logbnr   | src,       dst            | 17-80 |
| 0x68B  |   REG        | roundr   | src,       dst            | 17-119 |
| 0x68C  |   REG        | sinr     | src,       dst            | 17-134 |
| 0x68D  |   REG        | cosr     | src,       dst            | 17-52 |
| 0x68E  |   REG        | tanr     | src,       dst            | 17-151 |
| 0x68F  |   REG        | c1assr   | src                       | 17-32 |
| 0x690  |   REG        | atanrl   | src1,      src2,   dst    | 17-13 |
| 0x691  |   REG        | logeprl  | src1,      src2,   dst    | 17-82 |
| 0x692  |   REG        | logrl    | src1,      src2,   dst    | 17-85 |
| 0x693  |   REG        | remrl    | src1,      src2,   dst    | 17-112 |
| 0x694  |   REG        | cmporl   | src1,      src2           | 17-38 |
| 0x695  |   REG        | cmprl    | src1,      src2           | 17-40 |
| 0x698  |   REG        | sqrtrl   | src,       dst            | 17-137 |
| 0x699  |   REG        | exprl    | src,       dst            | 17-66 |
| 0x69A  |   REG        | logbnrl  | src,       dst            | 17-80 |
| 0x69B  |   REG        | roundrl  | src,       dst            | 17-119 |
| 0x69C  |   REG        | sinrl    | src,       dst            | 17-134 |
| 0x69D  |   REG        | cosrl    | src,       dst            | 17-52 |
| 0x69E  |   REG        | tanrl    | src,       dst            | 17-151 |
| 0x69F  |   REG        | c1assrl  | src                       | 17-32 |
| 0x6CO  |   REG        | cvtri    | src,       dst            | 17-56 |
| 0x6Cl  |   REG        | cvtril   | src,       dst            | 17-56 |
| 0x6C2  |   REG        | cvtzri   | src,       dst            | 17-56 |
| 0x6C3  |   REG        | cvtzril  | src,       dst            | 17-56 |
| 0x6C9  |   REG        | movr     | src,       dst            | 17-97 |
| 0x6D9  |   REG        | movrl    | src,       dst            | 17-97 |
| 0x6E2  |   REG        | cpysre   | src1,      src2,   dst    | 17-54 |
| 0x6E3  |   REG        | cpyrsre  | src1,      src2,   dst    | 17-54 |
| 0x6E9  |   REG        | movre    | src,       dst            | 17-97 |
| 0x701  |   REG        | mulo     | src1,      src2,   dst    | 17-100 |
| 0x708  |   REG        | remo     | src1,      src2,   dst    | 17-111 |
| 0x70B  |   REG        | divo     | src1,      src2,   dst    | 17-59 |
| 0x741  |   REG        | muli     | src1,      src2,   dst    | 17-100 |
| 0x748  |   REG        | remi     | src1,      src2,   dst    | 17-111 |
| 0x749  |   REG        | modi     | src1,      src2,   dst    | 17-90 |
| 0x74B  |   REG        | divi     | src1,      src2,   dst    | 17-59 |
| 0x78B  |   REG        | divr     | src1,      src2,   dst    | 17-60 |
| 0x78C  |   REG        | muir     | src1,      src2,   dst    | 17-101 |
| 0x78D  |   REG        | subr     | src1,      src2,   dst    | 17-143 |
| 0x78F  |   REG        | addr     | src1,      src2,   dst    | 17-8 |
| 0x79B  |   REG        | divrl    | src1,      src2,   dst    | 17-60 |
| 0x79C  |   REG        | mulrl    | src1,      src2,   dst    | 17-101 |
| 0x79D  |   REG        | subrl    | src1,      src2,   dst    | 17-143 | 
| 0x79F  |   REG        | addrl    | src1,      src2,   dst    | 17-8 |
