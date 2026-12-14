(* The core's I/O port (Core.O's io_* signals), as the devices see it. *)

module T = struct
  type 'a t =
    { addr : 'a [@bits 16]
    ; re : 'a
    ; we : 'a
    ; wdata : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

include T

let of_core (o : _ Core.O.t) = { addr = o.io_addr; re = o.io_re; we = o.io_we; wdata = o.io_wdata }
