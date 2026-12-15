(* LiteDRAM's control registers for the Nexys A7's DDR2 (byte addresses,
   from ddr/build/csr.csv) and the values its bring-up uses (from
   ddr/build/software/include/generated/sdram_phy.h). Shared by the host's
   bring-up (host/ddr_init.ml) and the board's (src/ddr_init_hw.ml). *)

let init_done = 0x0000
let phy_rst = 0x0800
let dly_sel = 0x0804
let rdly_dq_rst = 0x0814
let rdly_dq_inc = 0x0818
let rdly_dq_bitslip_rst = 0x081c
let rdly_dq_bitslip = 0x0820
let rdphase = 0x082c
let wrphase = 0x0830
let dfii_control = 0x1000

(* DFII phase p's registers. *)
let pi p n = 0x1004 + (p * 0x18) + (n * 4)
let command p = pi p 0
let command_issue p = pi p 1
let address p = pi p 2
let baddress p = pi p 3
let wrdata p = pi p 4
let rddata p = pi p 5

(* DFII control and command bits. *)
let sel = 0x01
let cke = 0x02
let odt = 0x04
let reset_n = 0x08
let cs = 0x01
let we = 0x02
let cas = 0x04
let ras = 0x08
let cmd_wrdata = 0x10
let cmd_rddata = 0x20

(* Reads on phase 1, writes on phase 0; 32 delay taps and 8 bitslips; two
   byte lanes (modules). *)
let rd_phase = 1
let wr_phase = 0
let delays = 32
let bitslips = 8
let modules = 2

(* The initialisation sequence (init_sequence() in sdram_phy.h), as register
   writes and waits in milliseconds, after the PHY's reset. *)
type step =
  | Write of int * int
  | Wait_ms of int

let issue p ~a ~ba cmd =
  [ Write (address p, a); Write (baddress p, ba); Write (command p, cmd); Write (command_issue p, 1) ]
;;

let mrs = ras lor cas lor we lor cs
let precharge_all = issue 0 ~a:0x400 ~ba:0 (ras lor we lor cs)

let start =
  [ Write (rdphase, rd_phase)
  ; Write (wrphase, wr_phase)
  ; Write (dfii_control, cke lor odt lor reset_n) (* software control *)
  ; Write (phy_rst, 1)
  ; Wait_ms 1
  ; Write (phy_rst, 0)
  ; Write (address 0, 0)
  ; Write (baddress 0, 0)
  ; Write (dfii_control, cke lor odt lor reset_n)
  ; Wait_ms 10
  ]
  @ precharge_all
  @ issue 0 ~a:0 ~ba:3 mrs (* EMR3 *)
  @ issue 0 ~a:0 ~ba:2 mrs (* EMR2 *)
  @ issue 0 ~a:0 ~ba:1 mrs (* EMR *)
  @ issue 0 ~a:0x532 ~ba:0 mrs (* MR: reset DLL, CL=3, BL=4 *)
  @ [ Wait_ms 1 ]
  @ precharge_all
  @ issue 0 ~a:0 ~ba:0 (ras lor cas lor cs) (* auto refresh *)
  @ issue 0 ~a:0 ~ba:0 (ras lor cas lor cs)
  @ issue 0 ~a:0x432 ~ba:0 mrs (* MR: CL=3, BL=4 *)
  @ [ Wait_ms 1 ]
  @ issue 0 ~a:0x380 ~ba:1 mrs (* EMR: OCD default *)
  @ issue 0 ~a:0 ~ba:1 mrs (* EMR: OCD exit *)
;;

(* Read leveling's set-up: activate bank 0, row 0; select both lanes;
   bitslip 0. *)
let leveling_start =
  issue 0 ~a:0 ~ba:0 (ras lor cs) @ [ Write (dly_sel, (1 lsl modules) - 1); Write (rdly_dq_bitslip_rst, 1) ]
;;

(* After leveling: precharge, hand the DRAM to the controller, and say so. *)
let finish =
  [ Write (dly_sel, 0) ]
  @ precharge_all
  @ [ Write (dfii_control, sel lor cke lor odt lor reset_n); Write (init_done, 1) ]
;;

(* The burst a leveling test writes (phase 0, its data in wrdata 0 and 1)
   and reads back (phase 1, into rddata 0 and 1). *)
let burst_write = issue wr_phase ~a:0 ~ba:0 (cas lor we lor cs lor cmd_wrdata)
let burst_read = issue rd_phase ~a:0 ~ba:0 (cas lor cs lor cmd_rddata)
