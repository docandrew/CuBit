------------------------------------------------------------------------------
--  CuBitOS — AArch64 ACPI GTDT (Generic Timer Description Table) Parser
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with Virtmem;

package body Acpi_Gtdt with SPARK_Mode => Off is

   GTDT_Min_Header_Bytes : constant Unsigned_32 := 96;
   Timer_Type_SBSA_WDT   : constant Unsigned_8  := 1;
   SBSA_WDT_Min_Length   : constant Unsigned_16 := 28;
   Max_Platform_Timers   : constant Unsigned_32 := 64;
   Flag_Secured          : constant Unsigned_32 := 16#0000_0004#;

   Current_Watchdog : Watchdog_Descriptor := (others => <>);

   function Read_U8 (Addr : Integer_Address) return Unsigned_8 is
      V : Unsigned_8 with Import, Address => To_Address (Addr);
   begin
      return V;
   end Read_U8;

   function Read_U16 (Addr : Integer_Address) return Unsigned_16 is
   begin
      return Unsigned_16 (Read_U8 (Addr))
        or Shift_Left (Unsigned_16 (Read_U8 (Addr + 1)), 8);
   end Read_U16;

   function Read_U32 (Addr : Integer_Address) return Unsigned_32 is
   begin
      return Unsigned_32 (Read_U8 (Addr))
        or Shift_Left (Unsigned_32 (Read_U8 (Addr + 1)), 8)
        or Shift_Left (Unsigned_32 (Read_U8 (Addr + 2)), 16)
        or Shift_Left (Unsigned_32 (Read_U8 (Addr + 3)), 24);
   end Read_U32;

   function Read_U64 (Addr : Integer_Address) return Unsigned_64 is
   begin
      return Unsigned_64 (Read_U32 (Addr))
        or Shift_Left (Unsigned_64 (Read_U32 (Addr + 4)), 32);
   end Read_U64;

   function Valid_MMIO_Page (Phys : Unsigned_64) return Boolean is
   begin
      return Phys /= 0
        and then (Phys mod Unsigned_64 (Virtmem.PAGE_SIZE)) = 0
        and then Phys <= Unsigned_64 (Virtmem.PhysAddress'Last) - 16#0FFF#;
   end Valid_MMIO_Page;

   procedure Reset is
   begin
      Current_Watchdog := (others => <>);
   end Reset;

   procedure Parse
     (Table_Addr   : System.Address;
      Table_Length : Unsigned_32)
   is
      Base       : constant Integer_Address := To_Integer (Table_Addr);
      Timer_Cnt  : Unsigned_32;
      Timer_Off  : Unsigned_32;
      Pos        : Unsigned_32;
      Limit_Cnt  : Unsigned_32;
   begin
      if Table_Length < GTDT_Min_Header_Bytes then
         return;
      end if;

      Timer_Cnt := Read_U32 (Base + 88);
      Timer_Off := Read_U32 (Base + 92);

      if Timer_Cnt = 0
        or else Timer_Off < GTDT_Min_Header_Bytes
        or else Timer_Off >= Table_Length
      then
         return;
      end if;

      Pos := Timer_Off;
      Limit_Cnt := Unsigned_32'Min (Timer_Cnt, Max_Platform_Timers);

      for I in 1 .. Limit_Cnt loop
         pragma Unreferenced (I);
         exit when Pos > Table_Length - 3;

         declare
            Entry_Addr : constant Integer_Address := Base + Integer_Address (Pos);
            P_Type     : constant Unsigned_8  := Read_U8 (Entry_Addr);
            P_Len      : constant Unsigned_16 := Read_U16 (Entry_Addr + 1);
         begin
            exit when P_Len < 3 or else Unsigned_32 (P_Len) > Table_Length - Pos;

            if P_Type = Timer_Type_SBSA_WDT and then P_Len >= SBSA_WDT_Min_Length then
               declare
                  Refresh_Base : constant Unsigned_64 := Read_U64 (Entry_Addr + 4);
                  Control_Base : constant Unsigned_64 := Read_U64 (Entry_Addr + 12);
                  GSIV         : constant Unsigned_32 := Read_U32 (Entry_Addr + 20);
                  Flags        : constant Unsigned_32 := Read_U32 (Entry_Addr + 24);
               begin
                  if (Flags and Flag_Secured) = 0
                    and then not Current_Watchdog.Valid
                    and then Valid_MMIO_Page (Refresh_Base)
                    and then Valid_MMIO_Page (Control_Base)
                  then
                     Current_Watchdog :=
                       (Valid        => True,
                        Refresh_Base => Refresh_Base,
                        Control_Base => Control_Base,
                        GSIV         => GSIV,
                        Flags        => Flags);
                     return;
                  end if;
               end;
            end if;

            Pos := Pos + Unsigned_32 (P_Len);
         end;
      end loop;
   end Parse;

   function Watchdog return Watchdog_Descriptor is (Current_Watchdog);

   procedure Adopt (Desc : Watchdog_Descriptor) is
   begin
      Current_Watchdog := Desc;
   end Adopt;

end Acpi_Gtdt;
