/* ZINC's I/O primitives for the reference runtime (isa/primitive.ml's
   Device, isa/io_map.ml), so that test programs using them run under
   ocamlrund too. Only the test registers exist: the id, and a scratch
   register that reads back what was written. build-ocamlrund-i686.sh copies
   this file into the runtime. */

#include <caml/mlvalues.h>

#define ZINC_IO_ID 0x0000
#define ZINC_IO_SCRATCH 0x0001
#define ZINC_IO_ID_VALUE 0x5A1C

static intnat zinc_io_scratch_value = 0;

CAMLprim value zinc_io_read(value address)
{
  switch (Long_val(address) & 0xFFFF) {
  case ZINC_IO_ID: return Val_long(ZINC_IO_ID_VALUE);
  case ZINC_IO_SCRATCH: return Val_long(zinc_io_scratch_value);
  default: return Val_long(0);
  }
}

CAMLprim value zinc_io_write(value address, value v)
{
  if ((Long_val(address) & 0xFFFF) == ZINC_IO_SCRATCH)
    zinc_io_scratch_value = Long_val(v);
  return Val_unit;
}

/* The board's clock for the firmware's file times: nothing to do here. */
CAMLprim value zinc_set_clock(value offset)
{
  (void)offset;
  return Val_unit;
}

/* A register read [len] times into bytes from [ofs], and written from them:
   the core does these in a loop (a frame to or from the MAC, say). */
CAMLprim value zinc_io_read_bytes(value address, value b, value ofs, value len)
{
  for (intnat k = 0; k < Long_val(len); k++)
    Bytes_val(b)[Long_val(ofs) + k] = (unsigned char)Long_val(zinc_io_read(address));
  return Val_unit;
}

CAMLprim value zinc_io_write_bytes(value address, value b, value ofs, value len)
{
  for (intnat k = 0; k < Long_val(len); k++)
    zinc_io_write(address, Val_long(Bytes_val(b)[Long_val(ofs) + k]));
  return Val_unit;
}
