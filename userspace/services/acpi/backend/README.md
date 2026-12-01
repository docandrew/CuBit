# PCI configuration window client

`ACPI_PCI_Window_Client` (`native/`) reads and writes PCI configuration space
through devmgr's broker (`CuBit.Firmware_Data_Exchange`). The check
applications (`acpi-pci-check`, `acpi-data-check`, `platform-pool-check`)
use it; acpi.svc uses the broker from `server/native`.
