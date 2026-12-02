pragma Ada_2022;
package body Name_Bindings with SPARK_Mode is
   use type NA.Address;

   Loopback : constant NA.Address := [15 => 1, others => 0];   --  ::1

   function Plus (Now, Delta_Ms : Unsigned_64) return Unsigned_64 is
     (if Now > Unsigned_64'Last - Delta_Ms then Unsigned_64'Last else Now + Delta_Ms);

   --  IPv4 (mapped) a.b.c.d within the IPv4 prefix Net/Length.
   function In_IPv4 (A : NA.Address; Net : Unsigned_32; Length : Natural) return Boolean is
     (NA.Matches (A, NA.Mapped (Net), NA.Mapped_Prefix + Length))
   with Pre => Length <= 32;

   function Never_By_Name (A : NA.Address) return Boolean is
     (A = NA.Unspecified or else
      A = Loopback or else
      (A (0) = 16#FE# and then (A (1) and 16#C0#) = 16#80#) or else        --  fe80::/10
      (A (0) and 16#FE#) = 16#FC# or else                                --  fc00::/7
      In_IPv4 (A, 16#0000_0000#, 8) or else                              --  0.0.0.0/8
      In_IPv4 (A, 16#0A00_0000#, 8) or else                              --  10.0.0.0/8
      In_IPv4 (A, 16#7F00_0000#, 8) or else                              --  127.0.0.0/8
      In_IPv4 (A, 16#A9FE_0000#, 16) or else                             --  169.254.0.0/16
      In_IPv4 (A, 16#AC10_0000#, 12) or else                             --  172.16.0.0/12
      In_IPv4 (A, 16#C0A8_0000#, 16) or else                             --  192.168.0.0/16
      In_IPv4 (A, 16#6440_0000#, 10));                                   --  100.64.0.0/10

   procedure Bind
     (T : in out Table; Name, Canonical : DNS_Message.Name; Address : NA.Address;
      TTL_Seconds : Unsigned_32; Provenance : CuBit.Name_Provenance.Record_Fields;
      Now : Unsigned_64; Evicted : out Boolean)
   is
      Seconds : constant Unsigned_64 :=
        Unsigned_64'Min (Unsigned_64 (TTL_Seconds), Maximum_TTL_Seconds);
      Expires : constant Unsigned_64 := Plus (Now, Seconds * Milliseconds_Per_Second);
      Chosen : Slot := Slot'First;
      Oldest : Unsigned_64 := Unsigned_64'Last;
      Found : Boolean := False;
   begin
      Evicted := False;
      --  The same pair again: refresh it.
      for I in Slot loop
         if T.Entries (I).Used and then T.Entries (I).Address = Address and then
           DNS_Message.Same (T.Entries (I).Name, Name)
         then
            T.Entries (I).Expires := Unsigned_64'Max (T.Entries (I).Expires, Expires);
            T.Entries (I).Last_Used := Now;
            T.Entries (I).Canonical := Canonical;
            T.Entries (I).Provenance := Provenance;
            return;
         end if;
      end loop;
      --  A free slot, else an expired one, else the least recently used.
      for I in Slot loop
         if not T.Entries (I).Used or else Plus (T.Entries (I).Expires, Grace_Milliseconds) <= Now then
            Chosen := I;
            Found := True;
            exit;
         elsif T.Entries (I).Last_Used < Oldest then
            Oldest := T.Entries (I).Last_Used;
            Chosen := I;
         end if;
      end loop;
      if not Found then
         Evicted := True;
         if T.Evictions < Unsigned_64'Last then
            T.Evictions := T.Evictions + 1;
         end if;
      end if;
      T.Entries (Chosen) :=
        (Used => True, Address => Address, Name => Name, Canonical => Canonical,
         Expires => Expires, Last_Used => Now, Provenance => Provenance);
   end Bind;

   procedure Find
     (T : in out Table; Address : NA.Address; Now : Unsigned_64;
      Result : out Verdict; Name : out DNS_Message.Name; At_Slot : out Slot)
   is
   begin
      Result := Unbound;
      Name := DNS_Message.Root;
      At_Slot := Slot'First;
      for I in Slot loop
         pragma Loop_Invariant (if Result /= Unbound then DNS_Message.Well_Formed (Name));
         if T.Entries (I).Used and then T.Entries (I).Address = Address and then
           DNS_Message.Well_Formed (T.Entries (I).Name)
         then
            declare
               This : constant Verdict :=
                 (if Now < T.Entries (I).Expires then Bound
                  elsif Now < Plus (T.Entries (I).Expires, Grace_Milliseconds) then Bound_In_Grace
                  else Unbound);
            begin
               --  A fresh binding is the better answer: keep looking only
               --  while what was found is in its grace.
               if This = Bound or else (This = Bound_In_Grace and then Result = Unbound) then
                  Result := This;
                  Name := T.Entries (I).Name;
                  At_Slot := I;
                  T.Entries (I).Last_Used := Now;
               end if;
               exit when Result = Bound;
            end;
         end if;
      end loop;
   end Find;
   function Next_For_Name
     (T : Table; Name : DNS_Message.Name; After : Slot_Count; Now : Unsigned_64) return Slot_Count
   is
   begin
      for I in After + 1 .. Capacity loop
         if T.Entries (I).Used and then Now < T.Entries (I).Expires and then
           DNS_Message.Same (T.Entries (I).Name, Name)
         then
            return I;
         end if;
      end loop;
      return 0;
   end Next_For_Name;
end Name_Bindings;
