------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Launch arguments: the argument vector, environment and working
--  directory a launcher gives a new process (docs/process-arguments.md).
--
--  @description
--  A block is a header followed by NUL-terminated strings, little-endian:
--
--     0  u16  format version (Format_Version)
--     2  u16  directory count: 0, or 1 when a working directory follows
--     4  u32  argument count (argv[0], the program name, included)
--     8  u32  environment count
--    12  u32  string bytes
--    16  the argument strings, then the environment strings, then the
--        working directory if there is one, each ended by one NUL byte;
--        then, filling the rest of the block (at most
--        Maximum_Description_Bytes), the trailer: the table of outlet rings
--        the launcher lent the child (CuBit.Outlet_Rings), if any; then the
--        typed parameters section (CuBit.Parameter_Sections: the value of
--        the program's parameter record, checked by procmgr against its
--        .cubit.parameters signature), if the program declares parameters;
--        then the program's description (CuBit.Program_Descriptions: its
--        connectors and descriptor map), which procmgr attaches from the
--        program's .cubit.description after validating it. The child
--        decodes each part before use.
--
--  Arguments are data, never authority: nothing in a block grants access
--  to anything. The working directory is a name relative names start
--  from; the child's filesystem scopes decide what it may open there.
--  procmgr validates a block (Validate) before the kernel maps it
--  read-only into the child at Block_Address; the child validates it
--  again before use. Validate is proved to accept exactly the Well_Formed
--  blocks, and Next_String to stay within a well-formed block.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Launch_Arguments with Pure, SPARK_Mode is

   --  4: the typed parameters section joined the trailer.
   Format_Version      : constant := 4;
   Header_Bytes        : constant := 16;
   --  The trailer's budget, part by part. Each part's own unit states its
   --  bound as this budget and checks the relation where it is compiled:
   --  CuBit.Program_Descriptions.Maximum_Descriptor_Bytes,
   --  CuBit.Outlet_Rings.Maximum_Bytes and
   --  CuBit.Parameter_Sections.Maximum_Section_Bytes (a section header and
   --  at most Parameter_Value_Budget bytes of canonical source, which is
   --  also CuBit.Canonical_Readers.Maximum_Canonical).
   Description_Budget       : constant := 4096;
   Ring_Table_Budget        : constant := 272;
   Parameter_Header_Budget  : constant := 38;
   Parameter_Value_Budget   : constant := 1024;
   Parameter_Section_Budget : constant := Parameter_Header_Budget + Parameter_Value_Budget;
   Maximum_Description_Bytes : constant :=
     Ring_Table_Budget + Parameter_Section_Budget + Description_Budget;
   Maximum_Block_Bytes : constant := 64 * 1024;
   Maximum_Strings     : constant := 4096;   --  directory included
   Maximum_Directories : constant := 1;

   --  Where the kernel maps a process's block, read-only, and the page
   --  size it maps it in. Must match kernel/src/process_launch.ads.
   Block_Address : constant := 16#0000_5A00_0000_0000#;

   subtype Block_Length is Natural range 0 .. Maximum_Block_Bytes;
   subtype Present_Length is
     Block_Length range Header_Bytes .. Maximum_Block_Bytes;
   subtype String_Count is Natural range 0 .. Maximum_Strings;
   subtype Directory_Count is Natural range 0 .. Maximum_Directories;
   subtype Block_Index is Positive range 1 .. Maximum_Block_Bytes;
   --  A position one past the last byte is a valid cursor value.
   subtype Cursor is Positive range 1 .. Maximum_Block_Bytes + 1;
   type Block is array (Block_Index range <>) of Unsigned_8;

   --  Header field offsets (bytes from the start of the block).
   Version_Offset           : constant := 0;
   Directory_Count_Offset   : constant := 2;
   Argument_Count_Offset    : constant := 4;
   Environment_Count_Offset : constant := 8;
   String_Bytes_Offset      : constant := 12;
   Field_16_Bytes           : constant := 2;
   Field_32_Bytes           : constant := 4;

   Terminator : constant Unsigned_8 := 0;

   function Field_16 (Item : Block; Offset : Natural) return Unsigned_16 is
     (Unsigned_16 (Item (Offset + 1)) or
      Shift_Left (Unsigned_16 (Item (Offset + 2)), 8))
   with Pre => Item'First = 1 and then Item'Length >= Field_16_Bytes
               and then Offset <= Item'Length - Field_16_Bytes;

   function Field_32 (Item : Block; Offset : Natural) return Unsigned_32 is
     (Unsigned_32 (Item (Offset + 1)) or
      Shift_Left (Unsigned_32 (Item (Offset + 2)), 8) or
      Shift_Left (Unsigned_32 (Item (Offset + 3)), 16) or
      Shift_Left (Unsigned_32 (Item (Offset + 4)), 24))
   with Pre => Item'First = 1 and then Item'Length >= Field_32_Bytes
               and then Offset <= Item'Length - Field_32_Bytes;

   --  The strings' length is recorded; the description fills the rest.
   function Lengths_Valid (Item : Block) return Boolean is
     (Field_32 (Item, String_Bytes_Offset) <= Maximum_Block_Bytes
      and then Natural (Field_32 (Item, String_Bytes_Offset)) <= Item'Length - Header_Bytes
      and then Item'Length - Header_Bytes - Natural (Field_32 (Item, String_Bytes_Offset))
               <= Maximum_Description_Bytes)
   with Pre => Item'First = 1 and then Item'Length in Present_Length;

   function Header_Valid (Item : Block) return Boolean is
     (Item'Length in Present_Length
      and then Field_16 (Item, Version_Offset) = Format_Version
      and then Field_16 (Item, Directory_Count_Offset) <= Maximum_Directories
      and then Field_32 (Item, Argument_Count_Offset) <= Maximum_Strings
      and then Field_32 (Item, Environment_Count_Offset) <=
               Maximum_Strings - Field_32 (Item, Argument_Count_Offset)
      and then Unsigned_32 (Field_16 (Item, Directory_Count_Offset)) <=
               Maximum_Strings - Field_32 (Item, Argument_Count_Offset)
                 - Field_32 (Item, Environment_Count_Offset)
      and then Lengths_Valid (Item))
   with Pre => Item'First = 1;

   --  The last byte of the strings (Header_Bytes when there are none); the
   --  description is Item (Strings_Last (Item) + 1 .. Item'Last).
   function Strings_Last (Item : Block) return Natural is
     (Header_Bytes + Natural (Field_32 (Item, String_Bytes_Offset)))
   with Pre => Item'First = 1 and then Header_Valid (Item),
        Post => Strings_Last'Result in Header_Bytes .. Item'Last;

   function Arguments_Declared (Item : Block) return String_Count is
     (Natural (Field_32 (Item, Argument_Count_Offset)))
   with Pre => Item'First = 1 and then Header_Valid (Item);

   function Environment_Declared (Item : Block) return String_Count is
     (Natural (Field_32 (Item, Environment_Count_Offset)))
   with Pre => Item'First = 1 and then Header_Valid (Item);

   function Directory_Declared (Item : Block) return Directory_Count is
     (Natural (Field_16 (Item, Directory_Count_Offset)))
   with Pre => Item'First = 1 and then Header_Valid (Item);

   function Strings_Declared (Item : Block) return String_Count is
     (String_Count (Field_32 (Item, Argument_Count_Offset) +
                    Field_32 (Item, Environment_Count_Offset) +
                    Unsigned_32 (Field_16 (Item, Directory_Count_Offset))))
   with Pre => Item'First = 1 and then Header_Valid (Item);

   --  The number of terminators among the string bytes up to Last.
   function Terminators (Item : Block; Last : Natural) return Natural is
     (if Last <= Header_Bytes then 0
      else Terminators (Item, Last - 1) +
           (if Item (Last) = Terminator then 1 else 0))
   with Ghost,
        Pre => Item'First = 1 and then Last <= Item'Last,
        Post => (if Last <= Header_Bytes then Terminators'Result = 0
                 else Terminators'Result <= Last - Header_Bytes),
        Subprogram_Variant => (Decreases => Last);

   --  A valid header; the string bytes end with a terminator; and they hold
   --  exactly as many terminators as declared strings. Together: exactly
   --  Strings_Declared strings, each terminated, and nothing else among
   --  the strings. The description after them is checked by its decoder.
   function Well_Formed (Item : Block) return Boolean is
     (Header_Valid (Item)
      and then (Strings_Last (Item) = Header_Bytes
                or else Item (Strings_Last (Item)) = Terminator)
      and then Terminators (Item, Strings_Last (Item)) = Strings_Declared (Item))
   with Ghost, Pre => Item'First = 1;

   type Validation is
     (Valid, Wrong_Length, Unknown_Format, Too_Many_Directories,
      Too_Many_Strings, Length_Mismatch, Unterminated, Count_Mismatch);

   function Validate (Item : Block) return Validation
   with Pre => Item'First = 1,
        Post => (Validate'Result = Valid) = Well_Formed (Item);

   --  The string starting at Position: its bytes are Position .. Last (an
   --  empty string has Last = Position - 1); Next starts the one after it.
   procedure Next_String
     (Item : Block; Position : Positive; Last : out Natural;
      Next : out Cursor)
   with Pre => Item'First = 1 and then Well_Formed (Item)
               and then Position in Header_Bytes + 1 .. Strings_Last (Item),
        Post => Last in Position - 1 .. Strings_Last (Item) - 1
                and then Item (Last + 1) = Terminator
                and then Next = Last + 2
                and then (for all K in Position .. Last =>
                            Item (K) /= Terminator);

   --  The bounds of string Index (1-based: arguments, then environment,
   --  then the directory).
   --  Found is False only if the block runs out first, which a well-formed
   --  block never does for Index <= Strings_Declared (tested, not proved).
   procedure Locate
     (Item : Block; Index : Positive; First : out Positive;
      Last : out Natural; Found : out Boolean)
   with Pre => Item'First = 1 and then Well_Formed (Item),
        Post => (if Found then First in Header_Bytes + 1 .. Strings_Last (Item)
                   and then Last in First - 1 .. Strings_Last (Item) - 1
                   and then Item (Last + 1) = Terminator);

   ---------------------------------------------------------------------------
   --  Encoder, for launchers. Arguments first, then environment entries,
   --  then at most one working directory.
   --  Finish validates the result with Validate, so a block it accepts is
   --  well formed whatever the encoder's own bookkeeping did.
   ---------------------------------------------------------------------------
   type Builder is record
      Data           : Block (1 .. Maximum_Block_Bytes) := [others => 0];
      Used           : Present_Length := Header_Bytes;
      Arguments      : String_Count := 0;
      Environment    : String_Count := 0;
      Directory      : Directory_Count := 0;
      In_Environment : Boolean := False;
   end record;

   function Builder_Valid (B : Builder) return Boolean is
     (B.Arguments + B.Environment + B.Directory <= Maximum_Strings);

   procedure Start (B : out Builder)
   with Post => Builder_Valid (B) and then B.Used = Header_Bytes;

   --  Rejected (B unchanged) if Value holds a NUL, does not fit, the string
   --  count is exhausted, a directory was added, or (for an argument)
   --  environment entries began.
   procedure Add_Argument
     (B : in out Builder; Value : String; Accepted : out Boolean)
   with Pre => Builder_Valid (B), Post => Builder_Valid (B);

   procedure Add_Environment
     (B : in out Builder; Value : String; Accepted : out Boolean)
   with Pre => Builder_Valid (B), Post => Builder_Valid (B);

   --  The working directory, last; rejected as Add_Environment is, and if
   --  one was added already.
   procedure Add_Directory
     (B : in out Builder; Value : String; Accepted : out Boolean)
   with Pre => Builder_Valid (B), Post => Builder_Valid (B);

   --  Writes the header. The block is B.Data (1 .. Length).
   procedure Finish
     (B : in out Builder; Length : out Present_Length; Accepted : out Boolean)
   with Pre => Builder_Valid (B),
        Post => Builder_Valid (B) and then Length = B.Used
                and then (if Accepted
                          then Well_Formed (B.Data (1 .. Length)));

   --  Attach the trailer (a ring table, if any, then the program's
   --  description) to a finished block that has none:
   --  Data (1 .. Length) on entry, Data (1 .. Length) after. procmgr does
   --  this with the description it read from the program's ELF and
   --  validated; the result is validated again here. Rejected (the block
   --  Data (1 .. Length) unchanged) if it does not fit or already has one.
   procedure Attach_Description
     (Data : in out Block; Length : in out Present_Length;
      Description : Block; Accepted : out Boolean)
   with Pre  => Data'First = 1 and then Data'Length = Maximum_Block_Bytes
                and then Description'Length <= Maximum_Description_Bytes,
        Post => (if Accepted then Well_Formed (Data (1 .. Length))
                 else Length = Length'Old);

   ---------------------------------------------------------------------------
   --  OP_LAUNCH, procmgr's spawn with launch arguments. The requester lends
   --  procmgr a grant holding the program name (Name_Bytes) followed by a
   --  launch block (Argument_Bytes; zero: none, the child gets no block):
   --    words (0) grant reference (CuBit.Grant_References wire form)
   --    words (1) name bytes, (2) argument bytes, (3) reserved (zero) in
   --      the low half and, in the high half, the length of delegated
   --      places after the block (CuBit.Launch_Grants.Request_Word)
   --  Reply OK: words (0) = the child's identity (as in its exit report),
   --  (1) = its launch handle's rights word, (2) = an outcome word for the
   --  handle (CuBit.Launch_Handles); a request that accepts a capability
   --  gets the handle with the reply. The child's kernel parent is procmgr
   --  (its session supervisor's process); procmgr tells the requester when
   --  it ends (CuBit.Child_Exits.Notice_Label).
   --  Reply error: words (0) = Launch_Failure; for Request_Withheld, words
   --  (1) .. (3) name the withheld request (Encode_Label).
   --  The request must come through a Launch badge on procmgr's endpoint
   --  (the startup binding "launch", CAP-012, docs/authority-model.md 7.5):
   --  the child is started into the badge's session and gets its install
   --  approval within the session's envelope, never the requester's
   --  authority.
   ---------------------------------------------------------------------------
   Launch_Operation     : constant := 16#0106#;
   Launch_Request_Words : constant := 4;

   --  Why procmgr did not start a program; the error reply of OP_LAUNCH
   --  (words (0)). Codes are fixed; a new reason takes a new
   --  code. A child that ends before it is useful is reported to its
   --  launcher separately and asynchronously (CuBit.Child_Exits).
   --  Not_Granted: the request came without a Launch badge, or the
   --  requester's launch table (CuBit.Launch_Authority) does not name the
   --  program.
   --  Spawn_Failed: procmgr, the kernel or a policy service could not finish
   --  setting the child up, for a reason none of the others names.
   --  Executable_Not_Found: no readable program file by that name.
   --  Startup_Table_Missing: the program has no typed startup table
   --  (.cubit.startup), e.g. it was linked before CAP-002.
   --  Startup_Table_Invalid: its startup table is malformed or disagrees
   --  with its capability requests.
   --  Manifest_Refused: its manifest or program description is unreadable,
   --  or asks for a role this launch may not have.
   --  Capability_Denied: policy refused a capability it requires.
   --  Service_Unavailable: a service it requires is not running.
   --  Render_Denied: GPU render admission refused it.
   --  Out_Of_Memory: no memory for the child or its capabilities.
   --  Typed program parameters (docs/ccl-launch-parameters.md):
   --  Parameters_Missing: the program declares parameters (every one is
   --  required) and the launch gave no value, or came through a path that
   --  cannot give one (OP_LAUNCH).
   --  Parameters_Rejected: the value is not of the program's parameter
   --  record: ill-typed, a field missing or unknown, a number outside its
   --  range, or a canonical source over its budget.
   --  Parameters_Unexpected: a value for a program that declares none.
   --  Parameter_Signature_Invalid: the program's .cubit.parameters is
   --  malformed.
   --  Request_Withheld: the program requires a request the session's
   --  envelope withholds; the reply names it (words (1) .. (3)).
   type Launch_Failure is
     (Malformed_Request, Grant_Unavailable, Arguments_Rejected, Spawn_Failed,
      Not_Granted, Executable_Not_Found, Startup_Table_Missing,
      Startup_Table_Invalid, Manifest_Refused, Capability_Denied,
      Service_Unavailable, Render_Denied, Out_Of_Memory,
      Parameters_Missing, Parameters_Rejected, Parameters_Unexpected,
      Parameter_Signature_Invalid, Request_Withheld,
      Signature_Tampered, Signature_Revoked,
      Signature_Untrusted_Signer, Signature_Unsigned);
   for Launch_Failure use
     (Malformed_Request => 1, Grant_Unavailable => 2,
      Arguments_Rejected => 3, Spawn_Failed => 4, Not_Granted => 5,
      Executable_Not_Found => 6, Startup_Table_Missing => 7,
      Startup_Table_Invalid => 8, Manifest_Refused => 9,
      Capability_Denied => 10, Service_Unavailable => 11,
      Render_Denied => 12, Out_Of_Memory => 13,
      Parameters_Missing => 14, Parameters_Rejected => 15,
      Parameters_Unexpected => 16, Parameter_Signature_Invalid => 17,
      Request_Withheld => 18, Signature_Tampered => 19,
      Signature_Revoked => 20, Signature_Untrusted_Signer => 21,
      Signature_Unsigned => 22);

   --  A reply word that names a Launch_Failure (the codes are contiguous),
   --  and which one.
   function Is_Failure (Word : Unsigned_64) return Boolean is
     (Word in Launch_Failure'Enum_Rep (Launch_Failure'First) ..
              Launch_Failure'Enum_Rep (Launch_Failure'Last));
   function Failure_Of (Word : Unsigned_64) return Launch_Failure is
     (case Word is
        when Launch_Failure'Enum_Rep (Malformed_Request)     => Malformed_Request,
        when Launch_Failure'Enum_Rep (Grant_Unavailable)     => Grant_Unavailable,
        when Launch_Failure'Enum_Rep (Arguments_Rejected)    => Arguments_Rejected,
        when Launch_Failure'Enum_Rep (Spawn_Failed)          => Spawn_Failed,
        when Launch_Failure'Enum_Rep (Not_Granted)           => Not_Granted,
        when Launch_Failure'Enum_Rep (Executable_Not_Found)  => Executable_Not_Found,
        when Launch_Failure'Enum_Rep (Startup_Table_Missing) => Startup_Table_Missing,
        when Launch_Failure'Enum_Rep (Startup_Table_Invalid) => Startup_Table_Invalid,
        when Launch_Failure'Enum_Rep (Manifest_Refused)      => Manifest_Refused,
        when Launch_Failure'Enum_Rep (Capability_Denied)     => Capability_Denied,
        when Launch_Failure'Enum_Rep (Service_Unavailable)   => Service_Unavailable,
        when Launch_Failure'Enum_Rep (Render_Denied)         => Render_Denied,
        when Launch_Failure'Enum_Rep (Out_Of_Memory)         => Out_Of_Memory,
        when Launch_Failure'Enum_Rep (Parameters_Missing)    => Parameters_Missing,
        when Launch_Failure'Enum_Rep (Parameters_Rejected)   => Parameters_Rejected,
        when Launch_Failure'Enum_Rep (Parameters_Unexpected) => Parameters_Unexpected,
        when Launch_Failure'Enum_Rep (Parameter_Signature_Invalid) => Parameter_Signature_Invalid,
        when Launch_Failure'Enum_Rep (Request_Withheld)      => Request_Withheld,
        when Launch_Failure'Enum_Rep (Signature_Tampered)    => Signature_Tampered,
        when Launch_Failure'Enum_Rep (Signature_Revoked)     => Signature_Revoked,
        when Launch_Failure'Enum_Rep (Signature_Untrusted_Signer) => Signature_Untrusted_Signer,
        when Launch_Failure'Enum_Rep (Signature_Unsigned)    => Signature_Unsigned,
        when others                                          => Spawn_Failed)
     with Pre  => Is_Failure (Word),
          Post => Launch_Failure'Enum_Rep (Failure_Of'Result) = Word;

   --  The withheld request's startup label in a Request_Withheld reply:
   --  words (1) .. (3), its bytes in order, little-endian, NUL padded; a
   --  longer label is cut to its first Withheld_Label_Bytes.
   Withheld_Label_Bytes : constant := 24;
   type Label_Words is array (1 .. 3) of Unsigned_64;
   subtype Label_Text is String (1 .. Withheld_Label_Bytes);
   subtype Label_Length is Natural range 0 .. Withheld_Label_Bytes;
   procedure Encode_Label (Label : String; Words : out Label_Words);
   procedure Decode_Label (Words : Label_Words; Text : out Label_Text; Length : out Label_Length);

   Maximum_Name_Bytes : constant := 255;
   subtype Name_Length is Natural range 1 .. Maximum_Name_Bytes;

   function Request_Valid (Name_Bytes, Argument_Bytes : Unsigned_64)
     return Boolean is
     (Name_Bytes in 1 .. Maximum_Name_Bytes
      and then (Argument_Bytes = 0
                or else Argument_Bytes in
                          Header_Bytes .. Maximum_Block_Bytes));

end CuBit.Launch_Arguments;
