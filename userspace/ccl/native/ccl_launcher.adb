with System.Storage_Elements;
with CuBit.Child_Exits;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Launch_Arguments;
with CuBit.Launch_Failure_Text;
with CuBit.Launch_Authority;
with CuBit.Launch_Grants;
with CuBit.Launching;
with CuBit.Process_IDs;
with CuBit.Messages;
with CuBit.Outlet_Rings;
with CuBit.Stream_Regions;
with CuBit.Streams;
with CuBit.Snapshot_Client;
with CuBit.Snapshot_Protocol;
with CCL_Native_Bindings;
with CCL_Places;

--  Programs on CuBit: the console's own launch table and each program's
--  description from procmgr (CuBit.Launching); a run lends a ring for each
--  outlet (launcher-owned outlet rings) and reads them in place, so no
--  line is lost to the child's exit.
package body CCL_Launcher is
   use Interfaces;
   package LA renames CuBit.Launch_Arguments;
   package LG renames CuBit.Launch_Grants;
   package LAuth renames CuBit.Launch_Authority;
   use type CuBit.Launching.Launch_Result;
   use type PD.Connector_Direction;
   use type PD.Element_Kind;
   use type PD.Check_Result;
   use type CuBit.Child_Exits.Termination_Kind;
   use type LA.Launch_Failure;
   use type CCL_Places.Result_Kind;
   use type CCL_Places.Files.File_Kind;

   NEWLINE : constant Unsigned_8 := 10;

   --  procmgr: the program's "process-manager" startup entry. Without one
   --  every launch is refused (No_Process_Manager).
   Launcher : constant CuBit.Launching.Launcher :=
     CuBit.Launching.Using (CuBit.Handles.Services.Process_Manager.Optional_Named ("process-manager"));
   MAXIMUM_LINE : constant := 200;
   type Partial is record
      Text : String (1 .. MAXIMUM_LINE) := [others => ' '];
      Length : Natural range 0 .. MAXIMUM_LINE := 0;
   end record;
   type Base_Array is array (PD.Connector_Index) of Unsigned_64;
   type Page_Array is array (PD.Connector_Index) of Natural;
   type Reference_Array is array (PD.Connector_Index) of CuBit.Handles.Memory_Objects.Memory;
   type Partial_Array is array (PD.Connector_Index) of Partial;
   type Run_State is record
      Active : Boolean := False;
      Child : CuBit.Launching.Child;
      Connector_Total : PD.Connector_Count := 0;
      Bases : Base_Array := [others => 0];      --  0: no ring for the outlet
      Pages : Page_Array := [others => 0];
      References : Reference_Array := [others => CuBit.Handles.Memory_Objects.No_Memory];
      Lines : Partial_Array;
      Exited : Boolean := False;
      How : Ending;
      Expect_Result : Boolean := False;
      Result_Identity : CuBit.Result_Signatures.Identity := [others => 0];
      Result_Base : Unsigned_64 := 0;
      Result_Ref : CuBit.Handles.Memory_Objects.Memory :=
        CuBit.Handles.Memory_Objects.No_Memory;
   end record;
   Runs : array (Run_Index) of Run_State;

   --  Rings of released runs: CAP_MEMORY wrappers are revoked & closed
   --  synchronously on release, so their pages are immediately reusable.
   MAXIMUM_SPARE : constant := 64;
   type Spare is record
      Base : Unsigned_64 := 0;          --  0: empty
      Pages : Natural := 0;
   end record;
   Spares : array (1 .. MAXIMUM_SPARE) of Spare;

   --  Pages for a ring of at least Pages, from the spares: 0 when none fit.
   function Take_Spare (Pages : Positive) return Unsigned_64 is
   begin
      for S of Spares loop
         if S.Base /= 0 and then S.Pages >= Pages then
            return Base : constant Unsigned_64 := S.Base do
               S := (others => <>);
            end return;
         end if;
      end loop;
      return 0;
   end Take_Spare;

   procedure Set_Why (Item : in out Program; Text : String) is
      Kept : constant Natural := Natural'Min (Text'Length, MAXIMUM_WHY);
   begin
      Item.Why := [others => ' '];
      Item.Why (1 .. Kept) := Text (Text'First .. Text'First + Kept - 1);
      Item.Why_Length := Kept;
   end Set_Why;

   --  Item for Name as procmgr describes it to this process: OP_DESCRIBE
   --  runs the launch's own admission (the table, and for a staged
   --  program a read scope over it and the Desktop's switch) before it
   --  reads anything.
   procedure Describe_Into (Name : String; Staged : Boolean; Item : out Program)
   with Pre => Name'Length in 1 .. MAXIMUM_NAME
   is
      package PS renames CuBit.Parameter_Signatures;
      package RS renames CuBit.Result_Signatures;
      use type PS.Validation;
      use type RS.Validation;
      Descriptor : PD.Bytes (1 .. PD.Maximum_Descriptor_Bytes);
      Described : PD.Descriptor_Length;
      Param_Desc : PS.Bytes (1 .. PS.Maximum_Descriptor_Bytes);
      Param_Len : PS.Descriptor_Length := 0;
      Result_Desc : RS.Bytes (1 .. RS.Maximum_Descriptor_Bytes);
      Result_Len : RS.Descriptor_Length := 0;
      Result : CuBit.Launching.Launch_Result;
      Sig_Result : CuBit.Launching.Launch_Result;
      Failure : LA.Launch_Failure;
      Sig_Failure : LA.Launch_Failure;
      Decoded : Boolean := False;
   begin
      Item := (others => <>);
      Item.Name (1 .. Name'Length) := Name;
      Item.Length := Name'Length;
      Item.Staged := Staged;
      CuBit.Launching.Describe (Launcher, Name, Descriptor, Described, Result, Failure);
      if Result /= CuBit.Launching.Launched then
         Item.State := Refused;
         Set_Why (Item,
           (if Result = CuBit.Launching.No_Process_Manager
            then "this process holds no process-manager grant"
            elsif Failure = LA.Not_Granted and then Staged
            then "procmgr refused this staged program (SIGN-001 trust check or launch scope — see logs procmgr)"
            elsif Failure = LA.Not_Granted
            then "procmgr does not admit it: the launch table does not name it"
            else CuBit.Launch_Failure_Text.Explanation (Failure)));
         return;
      end if;
      if Described > 0 then
         PD.Decode (Descriptor (1 .. Described), Item.Description, Decoded);
         if not Decoded then
            Item.State := Not_Described;
            Set_Why (Item, "its program description is malformed");
            return;
         end if;
      end if;
      CuBit.Launching.Describe_Signatures
        (Launcher, Name, Param_Desc, Param_Len, Result_Desc, Result_Len, Sig_Result, Sig_Failure);
      if Sig_Result = CuBit.Launching.Launched then
         if Param_Len > 0 and then PS.Validate (Param_Desc (1 .. Param_Len)) = PS.Valid then
            declare
               Root : constant String := PS.Root_Of (Param_Desc (1 .. Param_Len));
               Sig  : constant String := PS.Signature_Of (Param_Desc (1 .. Param_Len));
            begin
               Item.Has_Native_Parameters := True;
               Item.Parameter_Root_Length := Root'Length;
               Item.Parameter_Root (1 .. Root'Length) := Root;
               Item.Parameter_Signature_Length := Sig'Length;
               Item.Parameter_Signature (1 .. Sig'Length) := Sig;
            end;
         end if;
         if Result_Len > 0 and then RS.Validate (Result_Desc (1 .. Result_Len)) = RS.Valid then
            declare
               Root : constant String := RS.Root_Of (Result_Desc (1 .. Result_Len));
               Sig  : constant String := RS.Signature_Of (Result_Desc (1 .. Result_Len));
            begin
               Item.Has_Result := True;
               Item.Result_Root_Length := Root'Length;
               Item.Result_Root (1 .. Root'Length) := Root;
               Item.Result_Signature_Length := Sig'Length;
               Item.Result_Signature (1 .. Sig'Length) := Sig;
               Item.Result_Identity := RS.Identity_Of (Result_Desc (1 .. Result_Len));
            end;
         end if;
      end if;
      if Described = 0 and then not Item.Has_Native_Parameters and then not Item.Has_Result then
         Item.State := Not_Described;
         Set_Why (Item, "it declares no parameters, result, inlets or outlets");
      end if;
   end Describe_Into;

   --  The launch table procmgr holds for this process (Table = null: none).
   procedure Read_Table
     (Table : out CuBit.Launching.Launch_Table_Access; Valid : out Boolean)
   is
      use type CuBit.Launching.Launch_Table_Access;
      Answered : CuBit.Launching.Launch_Result;
   begin
      CuBit.Launching.Launch_Table (Launcher, Table, Answered);
      Valid := Answered = CuBit.Launching.Launched
        and then Table /= null
        and then Table'Length > 0
        and then Table'Last < Positive'Last
        and then LAuth.Valid (Table.all);
      if not Valid and then Table /= null then
         CuBit.Launching.Free_Launch_Table (Table);
      end if;
   end Read_Table;

   function Ends_With (Text, Suffix : String) return Boolean is
     (Text'Length >= Suffix'Length
      and then Text (Text'Last - Suffix'Length + 1 .. Text'Last) = Suffix);

   PROGRAM_SUFFIX : constant String := ".app";
   SERVICE_SUFFIX : constant String := ".svc";
   Build_Output   : String (1 .. 4_096) := [others => ' '];

   --  One directory listing at a time: too large for the stack.
   Listing : CCL_Places.Listing;

   procedure Programs (Items : out Program_Array; Count : out Program_Count; More : out Boolean) is
      Table : CuBit.Launching.Launch_Table_Access := null;
      Valid : Boolean;

      --  Directories still to walk, breadth first, with their depth below
      --  the staging directory.
      subtype Directory_Count is Natural range 0 .. MAXIMUM_STAGING_DIRECTORIES;
      type Pending is record
         Path : String (1 .. MAXIMUM_NAME) := [others => ' '];
         Length : Name_Length := 0;
         Depth : Natural range 0 .. MAXIMUM_STAGING_DEPTH := 0;
      end record;
      Queue : array (1 .. MAXIMUM_STAGING_DIRECTORIES) of Pending;
      Queued, Walked : Directory_Count := 0;

      procedure Add (Item : Program) is
      begin
         if Count = MAXIMUM_PROGRAMS then
            More := True;
         else
            Count := Count + 1;
            Items (Count) := Item;
         end if;
      end Add;

      procedure Push (Path : String; Depth : Natural) is
      begin
         if Path'Length > MAXIMUM_NAME or else Depth > MAXIMUM_STAGING_DEPTH
           or else Queued = MAXIMUM_STAGING_DIRECTORIES
         then
            More := True;
         else
            Queued := Queued + 1;
            Queue (Queued).Path (1 .. Path'Length) := Path;
            Queue (Queued).Length := Path'Length;
            Queue (Queued).Depth := Depth;
         end if;
      end Push;
   begin
      Items := [others => (others => <>)];
      Count := 0;
      More := False;
      Read_Table (Table, Valid);
      if not Valid then
         return;
      end if;
      for Index in 1 .. LAuth.Count (Table.all) loop
         declare
            First : Positive;
            Last : Natural;
            Found : Boolean;
         begin
            LAuth.Name_At (Table.all, Index, First, Last, Found);
            exit when not Found;
            if Last - First + 1 in 1 .. MAXIMUM_NAME then
               declare
                  Name : String (1 .. Last - First + 1);
                  Item : Program;
               begin
                  for K in Name'Range loop
                     Name (K) := Character'Val (Table (First + K - 1));
                  end loop;
                  if Name (Name'Last) = LAuth.Staging_Mark then
                     --  A staging directory: walked below, its programs by
                     --  their full names.
                     if Name'Length > 1 then
                        Push (Name (Name'First .. Name'Last - 1), 0);
                     end if;
                  else
                     Describe_Into (Name, False, Item);
                     Add (Item);
                  end if;
               end;
            end if;
         end;
      end loop;
      CuBit.Launching.Free_Launch_Table (Table);
      while Walked < Queued loop
         Walked := Walked + 1;
         declare
            Directory : constant Pending := Queue (Walked);
            Path : constant String := Directory.Path (1 .. Directory.Length);
            Listed : CCL_Places.Listed_Count;
            Total : Natural;
            Result : CCL_Places.Result_Kind;
         begin
            CCL_Places.List (Path, Listing, Listed, Total, Result);
            --  Not_Found: nothing staged yet. Access_Denied: the manifest
            --  names the directory but holds no read scope over it, so
            --  procmgr would refuse its programs anyway.
            if Result = CCL_Places.Listed_All then
               More := More or else Total > Listed;
               for E in 1 .. Listed loop
                  declare
                     Child : CCL_Places.Listed renames Listing (E);
                     Child_Name : constant String := Child.Name (1 .. Child.Name_Length);
                     Full : constant String := Path & "/" & Child_Name;
                     Item : Program;
                  begin
                     if Child_Name'Length = 0 or else Child_Name = "." or else Child_Name = ".." then
                        null;
                     elsif Child.Kind = CCL_Places.Files.Directory then
                        if Directory.Depth < MAXIMUM_STAGING_DEPTH then
                           Push (Full, Directory.Depth + 1);
                        end if;
                     elsif Child.Kind = CCL_Places.Files.File
                       and then (Ends_With (Child_Name, PROGRAM_SUFFIX)
                                 or else Ends_With (Child_Name, SERVICE_SUFFIX))
                     then
                        if Full'Length <= MAXIMUM_NAME then
                           Describe_Into (Full, True, Item);
                           Add (Item);
                        else
                           More := True;
                        end if;
                     end if;
                  end;
               end loop;
            elsif Result /= CCL_Places.Not_Found then
               CuBit.Messages.debugPrint
                 ("ccl-launcher: staging directory " & Path & " not listed (" & Result'Image & ")" &
                  ASCII.LF);
            end if;
         end;
      end loop;
      if More then
         CuBit.Messages.debugPrint
           ("ccl-launcher: more programs than" & MAXIMUM_PROGRAMS'Image & ", or a staging directory " &
            "past the walk's ceilings (depth" & MAXIMUM_STAGING_DEPTH'Image & "," &
            MAXIMUM_STAGING_DIRECTORIES'Image & " directories): the rest are not offered" & ASCII.LF);
      end if;
   end Programs;

   procedure Check (Name : String; Item : out Program) is
      Table : CuBit.Launching.Launch_Table_Access := null;
      Valid : Boolean;
      Named, Staged : Boolean := False;
   begin
      Item := (others => <>);
      if Name'Length not in 1 .. MAXIMUM_NAME then
         Item.State := Refused;
         Set_Why (Item, "that is not a program name (1 to" & MAXIMUM_NAME'Image & " bytes)");
         return;
      end if;
      Read_Table (Table, Valid);
      if Valid then
         Named := LAuth.Contains (Table.all, Name);
         Staged := not Named and then LAuth.Admits_Staged (Table.all, Name);
         CuBit.Launching.Free_Launch_Table (Table);
      end if;
      --  procmgr decides either way; only the sentence is this process's.
      Describe_Into (Name, Staged, Item);
      if Item.State = Refused and then not Named and then not Staged then
         Set_Why (Item,
           (if not Valid then "this process has no launch table"
            else "it is neither named by this process's launch table nor beneath one of its " &
                 "staging directories"));
      end if;
      if Item.State = Refused then
         CuBit.Messages.debugPrint
           ("ccl-launcher: " & Name & " refused: " & Item.Why (1 .. Item.Why_Length) & ASCII.LF);
      end if;
   end Check;

   procedure Say (Why : out String; Why_Length : out Natural; Text : String) is
      Kept : constant Natural := Natural'Min (Text'Length, Why'Length);
   begin
      Why := [others => ' '];
      Why (Why'First .. Why'First + Kept - 1) := Text (Text'First .. Text'First + Kept - 1);
      Why_Length := Kept;
   end Say;

   procedure Start
     (Name : String; Description : PD.Signature; V : PD.Values;
      Started_As : out Run; Result : out Start_Result;
      Why : out String; Why_Length : out Natural;
      Parameters : String := "";
      Expect_Result : Boolean := False;
      Result_Identity : CuBit.Result_Signatures.Identity := [others => 0])
   is
      Block : LA.Builder;
      Grants : LG.Builder;
      Region : LG.Bytes (1 .. LG.Maximum_Bytes);
      Region_Length : LG.Byte_Count := 0;
      Checked : PD.Check_Result;
      Rings : CuBit.Outlet_Rings.Table;
      Free : Natural := 0;
      Launched : CuBit.Launching.Launch_Result;
      Failure : LA.Launch_Failure;
      State : Run_State;
      Block_Built : Boolean := False;
      Block_Len : LA.Present_Length := LA.Header_Bytes;
   begin
      Started_As := (others => <>);
      Say (Why, Why_Length, "");
      for R in Runs'Range loop
         if not Runs (R).Active then
            Free := R;
            exit;
         end if;
      end loop;
      if Free = 0 then
         Result := Too_Many_Runs;
         Say (Why, Why_Length, "this console already follows" & MAXIMUM_RUNS'Image & " programs");
         return;
      end if;
      if Name'Length not in 1 .. LA.Maximum_Name_Bytes then
         Result := Refused;
         Say (Why, Why_Length, "no such program");
         return;
      end if;
      if Parameters'Length > 0 then
         LA.Start (Block);
         LA.Add_Argument (Block, Name, Block_Built);
         if Block_Built then
            LA.Finish (Block, Block_Len, Block_Built);
         end if;
         if not Block_Built then
            Result := Refused;
            Say (Why, Why_Length, "launch block could not be built");
            return;
         end if;
      else
         PD.Render (Description, V, Name, Block, Grants, Checked);
         if Checked /= PD.Matches then
            Result := Refused;
            Say (Why, Why_Length, "its parameters do not render: " & Checked'Image);
            return;
         end if;
         Block_Len := Block.Used;
         LG.Finish (Grants, Region, Region_Length);
      end if;
      --  A ring for each outlet, in this console's memory.
      State.Connector_Total := Description.Connector_Total;
      for P in 0 .. Description.Connector_Total - 1 loop
         if Description.Connectors (P).Direction = PD.Outlet
           and then Rings.Count < CuBit.Outlet_Rings.Maximum_Entries
         then
            declare
               Base : Unsigned_64 := Take_Spare (Description.Connectors (P).Pages);
               Grant : Unsigned_64;
               Reference : CuBit.Handles.Memory_Objects.Memory :=
                 CuBit.Handles.Memory_Objects.No_Memory;
               Lent : Boolean;
            begin
               CuBit.Launching.Lend_Ring
                 (Launcher, Description.Connectors (P).Pages,
                  (if Description.Connectors (P).Element = PD.Text_Lines
                   then CuBit.Streams.TYPE_TEXT_LINE else CuBit.Streams.TYPE_RAW_BYTES),
                  Base, Grant, Reference, Lent);
               if not Lent then
                  CuBit.Messages.debugPrint
                    ("ccl-console: no ring lent for a connector (base" & Base'Image & ")" & ASCII.LF);
               end if;
               if Lent then
                  State.Bases (P) := Base;
                  State.Pages (P) := Description.Connectors (P).Pages;
                  State.References (P) := Reference;
                  Rings.Count := Rings.Count + 1;
                  Rings.Entries (Rings.Count) := (Outlet => P, Grant => Grant);
               end if;
            end;
         end if;
      end loop;
      if Expect_Result and then Rings.Count < CuBit.Outlet_Rings.Maximum_Entries then
         declare
            Res_Base : Unsigned_64 := Take_Spare (1);
            Res_Grant : Unsigned_64 := 0;
            Res_Ref : CuBit.Handles.Memory_Objects.Memory :=
              CuBit.Handles.Memory_Objects.No_Memory;
            Lent : Boolean := False;
         begin
            CuBit.Launching.Lend_Result_Buffer (Launcher, Res_Base, Res_Grant, Res_Ref, Lent);
            if Lent then
               State.Expect_Result := True;
               State.Result_Identity := Result_Identity;
               State.Result_Base := Res_Base;
               State.Result_Ref := Res_Ref;
               Rings.Count := Rings.Count + 1;
               Rings.Entries (Rings.Count) :=
                 (Outlet => CuBit.Process_Result_Buffers.Ring_Index, Grant => Res_Grant);
            end if;
         end;
      end if;
      CuBit.Launching.Launch
        (Launcher, Name, Block.Data (1 .. Block_Len), Region (1 .. Region_Length),
         State.Child, Launched, Failure, Rings, Parameters);
      if Launched /= CuBit.Launching.Launched then
         Result := (if Launched = CuBit.Launching.No_Process_Manager then Not_Available else Refused);
         Say (Why, Why_Length,
              (case Failure is
                  when LA.Not_Granted => "procmgr refused launch (SIGN-001 signature/trust check " &
                    "or console authority — check logs procmgr)",
                  when LA.Arguments_Rejected => "procmgr refused its arguments or rings",
                  when others => CuBit.Launch_Failure_Text.Explanation (Failure)));
         return;
      end if;
      State.Active := True;
      Runs (Free) := State;
      Started_As := (Index => Free, Process => CuBit.Process_IDs.To_Word (State.Child.Process));
      Result := Started;
   end Start;

   procedure Start_Direct
     (Name : String; Description : out PD.Signature;
      Started_As : out Run; Result : out Start_Result;
      Why : out String; Why_Length : out Natural)
   is
      Descriptor : PD.Bytes (1 .. PD.Maximum_Descriptor_Bytes);
      Described  : PD.Descriptor_Length := 0;
      Desc_Res   : CuBit.Launching.Launch_Result;
      Desc_Fail  : LA.Launch_Failure;
      Decoded    : Boolean := False;
      Empty_V    : PD.Values;
   begin
      Description := (others => <>);
      Started_As := (others => <>);
      Say (Why, Why_Length, "");
      if Name'Length not in 1 .. LA.Maximum_Name_Bytes then
         Result := Refused;
         Say (Why, Why_Length, "program path is empty or too long");
         return;
      end if;
      CuBit.Launching.Describe (Launcher, Name, Descriptor, Described, Desc_Res, Desc_Fail);
      if Desc_Res /= CuBit.Launching.Launched then
         Result := (if Desc_Res = CuBit.Launching.No_Process_Manager then Not_Available else Refused);
         Say (Why, Why_Length,
              (if Desc_Res = CuBit.Launching.No_Process_Manager
               then "this console holds no process-manager grant"
               elsif Desc_Fail = LA.Not_Granted
               then "procmgr refused " & Name & " (outside launch scope or unsigned)"
               else CuBit.Launch_Failure_Text.Explanation (Desc_Fail)));
         return;
      end if;
      if Described > 0 then
         PD.Decode (Descriptor (1 .. Described), Description, Decoded);
         if not Decoded then
            Description := (others => <>);
         end if;
      end if;
      PD.Clear (Empty_V);
      Start (Name, Description, Empty_V, Started_As, Result, Why, Why_Length);
   end Start_Direct;

   --  Per-build line assembly and parsed "sign <64-hex>  <rel>" state.
   Build_Line_Buf  : String (1 .. MAXIMUM_LINE) := [others => ' '];
   Build_Line_Len  : Natural range 0 .. MAXIMUM_LINE := 0;
   Build_Exec      : String (1 .. MAXIMUM_NAME) := [others => ' '];
   Build_Exec_Len  : Natural range 0 .. MAXIMUM_NAME := 0;
   Build_Digest    : String (1 .. 64) := [others => ' '];
   Build_Digest_Len : Natural range 0 .. 64 := 0;

   procedure Put_Into (Dst : out String; Dst_Len : out Natural; Src : String) is
      Kept : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      Dst_Len := Kept;
      if Kept > 0 then
         Dst (Dst'First .. Dst'First + Kept - 1) := Src (Src'First .. Src'First + Kept - 1);
      end if;
   end Put_Into;

   function Normalize_Build_Rel (Raw : String) return String is
      P1 : constant String := "@system/work/remote/";
      P2 : constant String := "@ufs:0/work/remote/";
      P3 : constant String := "@nvme:0/work/remote/";
      P4 : constant String := "/work/remote/";
   begin
      if Raw'Length > P1'Length and then Raw (Raw'First .. Raw'First + P1'Length - 1) = P1 then
         return Raw (Raw'First + P1'Length .. Raw'Last);
      elsif Raw'Length > P2'Length and then Raw (Raw'First .. Raw'First + P2'Length - 1) = P2 then
         return Raw (Raw'First + P2'Length .. Raw'Last);
      elsif Raw'Length > P3'Length and then Raw (Raw'First .. Raw'First + P3'Length - 1) = P3 then
         return Raw (Raw'First + P3'Length .. Raw'Last);
      elsif Raw'Length > P4'Length and then Raw (Raw'First .. Raw'First + P4'Length - 1) = P4 then
         return Raw (Raw'First + P4'Length .. Raw'Last);
      elsif Raw'Length > 0 and then Raw (Raw'First) = '/' then
         return Raw (Raw'First + 1 .. Raw'Last);
      end if;
      return Raw;
   end Normalize_Build_Rel;

   procedure Inspect_Build_Line (Line : String) is
   begin
      if Line'Length > 5 + 64 + 1
        and then Line (Line'First .. Line'First + 4) = "sign "
      then
         Put_Into (Build_Digest, Build_Digest_Len, Line (Line'First + 5 .. Line'First + 5 + 63));
         declare
            Path_Start : Integer := Line'First + 5 + 64;
         begin
            while Path_Start <= Line'Last and then Line (Path_Start) = ' ' loop
               Path_Start := Path_Start + 1;
            end loop;
            if Path_Start <= Line'Last then
               Put_Into (Build_Exec, Build_Exec_Len,
                         "@system/work/remote/out/" & Line (Path_Start .. Line'Last));
            end if;
         end;
      end if;
   end Inspect_Build_Line;

   procedure Start_Build
     (Component_Path : String;
      Build_ID       : out Interfaces.Unsigned_64;
      Started        : out Boolean;
      Why            : out String;
      Why_Length     : out Natural)
   is
      package SC renames CuBit.Snapshot_Client;
      Rel : constant String := Normalize_Build_Rel (Component_Path);
      OK  : Boolean := False;
   begin
      Build_ID := 0;
      Started := False;
      Say (Why, Why_Length, "");
      Build_Line_Len := 0;
      Build_Exec_Len := 0;
      Build_Digest_Len := 0;

      if Rel'Length = 0 then
         Say (Why, Why_Length, "component path is empty");
         return;
      end if;
      SC.Bind
        (Observer => CCL_Native_Bindings.Snapshots_Observer,
         Control  => CCL_Native_Bindings.Snapshots_Control);
      if not SC.Has_Control then
         Say (Why, Why_Length, "snapshots-control service is unavailable in this session");
         return;
      end if;
      SC.Start_Build (Rel, Build_ID, OK);
      if not OK or else Build_ID = 0 then
         Say (Why, Why_Length, "snapshots.svc refused to start build (another build active or invalid path)");
         return;
      end if;
      Started := True;
   end Start_Build;

   procedure Poll_Build
     (Build_ID          : Interfaces.Unsigned_64;
      Done              : out Boolean;
      Exit_Code         : out Interfaces.Integer_64;
      Executable        : out String;
      Executable_Length : out Natural;
      Digest            : out String;
      Digest_Length     : out Natural)
   is
      package SC renames CuBit.Snapshot_Client;
      package SP renames CuBit.Snapshot_Protocol;
      State    : Unsigned_64 := SP.Build_Unknown;
      Raw_Exit : Unsigned_64 := 255;
      Got      : Natural := 0;
      OK       : Boolean := False;
   begin
      Done := False;
      Exit_Code := 0;
      Put_Into (Executable, Executable_Length, "");
      Put_Into (Digest, Digest_Length, "");

      SC.Poll_Build (Build_ID, State, Raw_Exit, Build_Output, Got, OK);
      if not OK or else State = SP.Build_Unknown then
         Done := True;
         Exit_Code := -1;
         return;
      end if;

      for I in 1 .. Got loop
         declare
            Ch : constant Character := Build_Output (I);
         begin
            if Ch = ASCII.LF then
               declare
                  L : constant String := Build_Line_Buf (1 .. Build_Line_Len);
               begin
                  Inspect_Build_Line (L);
                  Deliver (L);
               end;
               Build_Line_Len := 0;
            elsif Ch /= ASCII.CR then
               if Build_Line_Len < MAXIMUM_LINE then
                  Build_Line_Len := Build_Line_Len + 1;
                  Build_Line_Buf (Build_Line_Len) := Ch;
               end if;
            end if;
         end;
      end loop;

      if State in SP.Build_Finished | SP.Build_Failed then
         if Build_Line_Len > 0 then
            declare
               L : constant String := Build_Line_Buf (1 .. Build_Line_Len);
            begin
               Inspect_Build_Line (L);
               Deliver (L);
            end;
            Build_Line_Len := 0;
         end if;
         Done := True;
         Exit_Code := Integer_64 (Raw_Exit);
         if Build_Exec_Len > 0 then
            Put_Into (Executable, Executable_Length, Build_Exec (1 .. Build_Exec_Len));
         end if;
         if Build_Digest_Len > 0 then
            Put_Into (Digest, Digest_Length, Build_Digest (1 .. Build_Digest_Len));
         end if;
      end if;
   end Poll_Build;

   procedure Poll (Item : Run; Ended : out Boolean; How : out Ending) is
      State : Run_State renames Runs (Item.Index);
      Buffer : array (1 .. 4096) of Unsigned_8;
      Has_Ended : Boolean := False;
      Report : CuBit.Child_Exits.Report;

      procedure Drain (P : PD.Connector_Index) is
         Read : Natural;
         L : Partial renames State.Lines (P);
      begin
         loop
            Read := CuBit.Stream_Regions.Read_Owned
              (State.Bases (P), State.Pages (P), Buffer'Address, Buffer'Length);
            exit when Read = 0;
            for K in 1 .. Read loop
               if Buffer (K) = NEWLINE then
                  Deliver (P, L.Text (1 .. L.Length));
                  L.Length := 0;
               elsif L.Length < MAXIMUM_LINE then
                  L.Length := L.Length + 1;
                  L.Text (L.Length) := Character'Val (Buffer (K));
               end if;
            end loop;
         end loop;
      end Drain;
   begin
      Ended := False;
      How := (others => <>);
      if not State.Active or else CuBit.Process_IDs.To_Word (State.Child.Process) /= Item.Process then
         Ended := True;
         return;
      end if;
      if not State.Exited then
         CuBit.Launching.Poll_Exit (State.Child, Has_Ended, Report);
         if Has_Ended then
            State.Exited := True;
            State.How := (if Report.Kind = CuBit.Child_Exits.Exited
                          then (Kind => Exited, Code => Exit_Code (Report.Code))
                          else (Kind => Stopped, Code => 0));
         end if;
      end if;
      --  The rings outlive the child: drain them once more after its exit.
      for P in 0 .. State.Connector_Total - 1 loop
         if State.Bases (P) /= 0 then
            Drain (P);
         end if;
      end loop;
      if State.Exited then
         for P in 0 .. State.Connector_Total - 1 loop
            if State.Lines (P).Length > 0 then
               Deliver (P, State.Lines (P).Text (1 .. State.Lines (P).Length));
               State.Lines (P).Length := 0;
            end if;
         end loop;
         Ended := True;
         How := State.How;
      end if;
   end Poll;

   procedure Read_Result
     (Item   : Run;
      Value  : out String;
      Length : out Natural;
      State  : out CuBit.Process_Result_Buffers.Buffer_State)
   is
      Run_Rec : Run_State renames Runs (Item.Index);
      Len : CuBit.Process_Result_Buffers.Value_Length := 0;
   begin
      Value := [others => ' '];
      Length := 0;
      State := CuBit.Process_Result_Buffers.Empty;
      if not Run_Rec.Active
        or else CuBit.Process_IDs.To_Word (Run_Rec.Child.Process) /= Item.Process
        or else not Run_Rec.Expect_Result
        or else Run_Rec.Result_Base = 0
      then
         return;
      end if;
      declare
         Page : constant CuBit.Process_Result_Buffers.Page_Array
         with Import, Volatile, Address => System.Storage_Elements.To_Address
                (System.Storage_Elements.Integer_Address (Run_Rec.Result_Base));
         Local : constant CuBit.Process_Result_Buffers.Page_Array := Page;
      begin
         CuBit.Process_Result_Buffers.Read_Value
           (Local, Run_Rec.Result_Identity, Value, Len, State);
         Length := Len;
      end;
   end Read_Result;

   procedure Release (Item : Run) is
      package MO renames CuBit.Handles.Memory_Objects;
      State : Run_State renames Runs (Item.Index);
      Ignore_Rev : MO.ABI.Outcome;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Rev, Ignore_Close);
   begin
      if CuBit.Process_IDs.To_Word (State.Child.Process) /= Item.Process then
         return;
      end if;
      for P in 0 .. State.Connector_Total - 1 loop
         if State.Bases (P) /= 0 then
            if MO.Valid (State.References (P)) then
               Ignore_Rev := MO.Revoke (State.References (P));
               Ignore_Close := MO.Close (State.References (P));
               State.References (P) := MO.No_Memory;
            end if;
            for S of Spares loop
               if S.Base = 0 then
                  S := (Base => State.Bases (P), Pages => State.Pages (P));
                  exit;
               end if;
            end loop;
         end if;
      end loop;
      if State.Result_Base /= 0 then
         if MO.Valid (State.Result_Ref) then
            Ignore_Rev := MO.Revoke (State.Result_Ref);
            Ignore_Close := MO.Close (State.Result_Ref);
            State.Result_Ref := MO.No_Memory;
         end if;
         for S of Spares loop
            if S.Base = 0 then
               S := (Base => State.Result_Base, Pages => 1);
               exit;
            end if;
         end loop;
      end if;
      State := (others => <>);
   end Release;
end CCL_Launcher;
