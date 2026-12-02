# HID-over-I2C wire units

`HID_I2C_Descriptors` (the HID descriptor's bytes, Microsoft's HID over I2C
protocol, 5.1) and `HID_I2C_Wire` (the register transfers), shared with the
HID driver (`userspace/services/hid-i2c`). Transport bytes only: no
controller access or hardware authority.

acpi.svc's side, the offers it makes devmgr, is `ACPI_Server.HID_Offers`.

Tests: `tests/hid-i2c-descriptor`, `tests/hid-i2c-wire`.
