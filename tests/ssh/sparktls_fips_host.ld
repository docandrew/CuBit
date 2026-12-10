SECTIONS
{
  .fips_text : ALIGN(64)
  {
    __fips_text_start = .;
    */lib/tls/build/host/*.o(.text .text.*)
    __fips_text_end = .;
  }
}
INSERT AFTER .text;

SECTIONS
{
  .fips_rodata : ALIGN(64)
  {
    __fips_rodata_start = .;
    */lib/tls/build/host/*.o(.rodata .rodata.*)
    __fips_rodata_end = .;
  }
}
INSERT AFTER .rodata;
