Symbolic links to the few pure units of the CuBit runtime
(userspace/runtime/gnat) that acpi.svc's host-bridge snapshot needs
(CuBit.Host_Bridge_Windows and what it withs). The hosted test builds
cannot take the runtime directory itself: it carries the Ada runtime's own
sources, which must not replace the host compiler's.
