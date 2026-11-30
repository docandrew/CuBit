-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- AML opcodes (ACPI 6.5, section 20.3) and the operand signature of each:
-- what follows the opcode, in order. Extended opcodes (prefix 16#5B#) are
-- numbered 16#100# + their second byte. The machine reads operands by
-- walking a signature, so adding an opcode is one table entry.
-------------------------------------------------------------------------------
pragma Ada_2022;

package AML.Opcodes with SPARK_Mode, Pure is

    subtype Opcode is Natural range 0 .. 16#1FF#;

    Extended : constant := 16#100#;

    ---------------------------------------------------------------------------
    --  Data and name prefixes
    ---------------------------------------------------------------------------

    Zero_Op          : constant Opcode := 16#00#;
    One_Op           : constant Opcode := 16#01#;
    Alias_Op         : constant Opcode := 16#06#;
    Name_Op          : constant Opcode := 16#08#;
    Byte_Prefix      : constant Opcode := 16#0A#;
    Word_Prefix      : constant Opcode := 16#0B#;
    DWord_Prefix     : constant Opcode := 16#0C#;
    String_Prefix    : constant Opcode := 16#0D#;
    QWord_Prefix     : constant Opcode := 16#0E#;
    Scope_Op         : constant Opcode := 16#10#;
    Buffer_Op        : constant Opcode := 16#11#;
    Package_Op       : constant Opcode := 16#12#;
    Var_Package_Op   : constant Opcode := 16#13#;
    Method_Op        : constant Opcode := 16#14#;
    External_Op      : constant Opcode := 16#15#;
    Dual_Name_Prefix : constant Opcode := 16#2E#;
    Multi_Name_Prefix : constant Opcode := 16#2F#;
    Root_Char        : constant Opcode := 16#5C#;
    Parent_Prefix    : constant Opcode := 16#5E#;
    Local0_Op        : constant Opcode := 16#60#;
    Local7_Op        : constant Opcode := 16#67#;
    Arg0_Op          : constant Opcode := 16#68#;
    Arg6_Op          : constant Opcode := 16#6E#;
    Ones_Op          : constant Opcode := 16#FF#;

    ---------------------------------------------------------------------------
    --  Expressions and statements
    ---------------------------------------------------------------------------

    Store_Op              : constant Opcode := 16#70#;
    Ref_Of_Op             : constant Opcode := 16#71#;
    Add_Op                : constant Opcode := 16#72#;
    Concat_Op             : constant Opcode := 16#73#;
    Subtract_Op           : constant Opcode := 16#74#;
    Increment_Op          : constant Opcode := 16#75#;
    Decrement_Op          : constant Opcode := 16#76#;
    Multiply_Op           : constant Opcode := 16#77#;
    Divide_Op             : constant Opcode := 16#78#;
    Shift_Left_Op         : constant Opcode := 16#79#;
    Shift_Right_Op        : constant Opcode := 16#7A#;
    And_Op                : constant Opcode := 16#7B#;
    NAnd_Op               : constant Opcode := 16#7C#;
    Or_Op                 : constant Opcode := 16#7D#;
    NOr_Op                : constant Opcode := 16#7E#;
    XOr_Op                : constant Opcode := 16#7F#;
    Not_Op                : constant Opcode := 16#80#;
    Find_Set_Left_Op      : constant Opcode := 16#81#;
    Find_Set_Right_Op     : constant Opcode := 16#82#;
    Deref_Of_Op           : constant Opcode := 16#83#;
    Concat_Res_Op         : constant Opcode := 16#84#;
    Mod_Op                : constant Opcode := 16#85#;
    Notify_Op             : constant Opcode := 16#86#;
    Size_Of_Op            : constant Opcode := 16#87#;
    Index_Op              : constant Opcode := 16#88#;
    Match_Op              : constant Opcode := 16#89#;
    Create_DWord_Field_Op : constant Opcode := 16#8A#;
    Create_Word_Field_Op  : constant Opcode := 16#8B#;
    Create_Byte_Field_Op  : constant Opcode := 16#8C#;
    Create_Bit_Field_Op   : constant Opcode := 16#8D#;
    Object_Type_Op        : constant Opcode := 16#8E#;
    Create_QWord_Field_Op : constant Opcode := 16#8F#;
    LAnd_Op               : constant Opcode := 16#90#;
    LOr_Op                : constant Opcode := 16#91#;
    LNot_Op               : constant Opcode := 16#92#;
    LEqual_Op             : constant Opcode := 16#93#;
    LGreater_Op           : constant Opcode := 16#94#;
    LLess_Op              : constant Opcode := 16#95#;
    To_Buffer_Op          : constant Opcode := 16#96#;
    To_Decimal_String_Op  : constant Opcode := 16#97#;
    To_Hex_String_Op      : constant Opcode := 16#98#;
    To_Integer_Op         : constant Opcode := 16#99#;
    To_String_Op          : constant Opcode := 16#9C#;
    Copy_Object_Op        : constant Opcode := 16#9D#;
    Mid_Op                : constant Opcode := 16#9E#;
    Continue_Op           : constant Opcode := 16#9F#;
    If_Op                 : constant Opcode := 16#A0#;
    Else_Op               : constant Opcode := 16#A1#;
    While_Op              : constant Opcode := 16#A2#;
    Noop_Op               : constant Opcode := 16#A3#;
    Return_Op             : constant Opcode := 16#A4#;
    Break_Op              : constant Opcode := 16#A5#;
    Break_Point_Op        : constant Opcode := 16#CC#;

    ---------------------------------------------------------------------------
    --  Extended (16#5B# xx)
    ---------------------------------------------------------------------------

    Mutex_Op          : constant Opcode := Extended + 16#01#;
    Event_Op          : constant Opcode := Extended + 16#02#;
    Cond_Ref_Of_Op    : constant Opcode := Extended + 16#12#;
    Create_Field_Op   : constant Opcode := Extended + 16#13#;
    Load_Table_Op     : constant Opcode := Extended + 16#1F#;
    Load_Op           : constant Opcode := Extended + 16#20#;
    Stall_Op          : constant Opcode := Extended + 16#21#;
    Sleep_Op          : constant Opcode := Extended + 16#22#;
    Acquire_Op        : constant Opcode := Extended + 16#23#;
    Signal_Op         : constant Opcode := Extended + 16#24#;
    Wait_Op           : constant Opcode := Extended + 16#25#;
    Reset_Op          : constant Opcode := Extended + 16#26#;
    Release_Op        : constant Opcode := Extended + 16#27#;
    From_BCD_Op       : constant Opcode := Extended + 16#28#;
    To_BCD_Op         : constant Opcode := Extended + 16#29#;
    Unload_Op         : constant Opcode := Extended + 16#2A#;
    Revision_Op       : constant Opcode := Extended + 16#30#;
    Debug_Op          : constant Opcode := Extended + 16#31#;
    Fatal_Op          : constant Opcode := Extended + 16#32#;
    Timer_Op          : constant Opcode := Extended + 16#33#;
    Region_Op         : constant Opcode := Extended + 16#80#;
    Field_Op          : constant Opcode := Extended + 16#81#;
    Device_Op         : constant Opcode := Extended + 16#82#;
    Processor_Op      : constant Opcode := Extended + 16#83#;
    Power_Resource_Op : constant Opcode := Extended + 16#84#;
    Thermal_Zone_Op   : constant Opcode := Extended + 16#85#;
    Index_Field_Op    : constant Opcode := Extended + 16#86#;
    Bank_Field_Op     : constant Opcode := Extended + 16#87#;
    Data_Region_Op    : constant Opcode := Extended + 16#88#;

    --  LNot followed by one of these is a single comparison opcode.
    LNot_Equal_Second   : constant Opcode := LEqual_Op;
    LLess_Equal_Second  : constant Opcode := LGreater_Op;
    LGreater_Equal_Second : constant Opcode := LLess_Op;

    ---------------------------------------------------------------------------
    --  Operand signatures
    ---------------------------------------------------------------------------

    --  What one operand position holds.
    type Operand_Class is
        (Term,         --  TermArg: an expression, evaluated
         Super_Name,   --  SuperName: where to read or write, not evaluated
         Target,       --  Target: a SuperName or NullName (discard)
         Simple_Name,  --  SimpleName: a name not called even if a method
         Slot_Or_Term, --  TermArg, but a Local or Arg kept as its slot (DerefOf)
         Name_String,  --  NameString, inline and unevaluated
         Byte_Data,    --  inline constants
         Word_Data,
         DWord_Data);

    Max_Operands : constant := 6;

    subtype Operand_Count is Natural range 0 .. Max_Operands;

    type Class_List is array (1 .. Max_Operands) of Operand_Class;

    --  How the machine treats an opcode once its operands are in.
    type Opcode_Form is
        (Unknown,       --  not an AML opcode here
         Expression,    --  plain operands, then evaluate
         Structured);   --  has a PkgLength or its own grammar; the
                        --  machine handles it by hand

    type Signature is record
        Form     : Opcode_Form   := Unknown;
        Count    : Operand_Count := 0;
        Operands : Class_List    := [others => Term];
    end record;

    T : constant Operand_Class := Term;
    S : constant Operand_Class := Super_Name;
    G : constant Operand_Class := Target;
    I : constant Operand_Class := Simple_Name;
    R : constant Operand_Class := Slot_Or_Term;
    N : constant Operand_Class := Name_String;
    B : constant Operand_Class := Byte_Data;
    W : constant Operand_Class := Word_Data;
    D : constant Operand_Class := DWord_Data;

    Signatures : constant array (Opcode) of Signature :=
        [Store_Op              => (Expression, 2, [T, S, T, T, T, T]),
         Ref_Of_Op             => (Expression, 1, [I, T, T, T, T, T]),
         Add_Op                => (Expression, 3, [T, T, G, T, T, T]),
         Concat_Op             => (Expression, 3, [T, T, G, T, T, T]),
         Subtract_Op           => (Expression, 3, [T, T, G, T, T, T]),
         Increment_Op          => (Expression, 1, [S, T, T, T, T, T]),
         Decrement_Op          => (Expression, 1, [S, T, T, T, T, T]),
         Multiply_Op           => (Expression, 3, [T, T, G, T, T, T]),
         Divide_Op             => (Expression, 4, [T, T, G, G, T, T]),
         Shift_Left_Op         => (Expression, 3, [T, T, G, T, T, T]),
         Shift_Right_Op        => (Expression, 3, [T, T, G, T, T, T]),
         And_Op                => (Expression, 3, [T, T, G, T, T, T]),
         NAnd_Op               => (Expression, 3, [T, T, G, T, T, T]),
         Or_Op                 => (Expression, 3, [T, T, G, T, T, T]),
         NOr_Op                => (Expression, 3, [T, T, G, T, T, T]),
         XOr_Op                => (Expression, 3, [T, T, G, T, T, T]),
         Not_Op                => (Expression, 2, [T, G, T, T, T, T]),
         Find_Set_Left_Op      => (Expression, 2, [T, G, T, T, T, T]),
         Find_Set_Right_Op     => (Expression, 2, [T, G, T, T, T, T]),
         Deref_Of_Op           => (Expression, 1, [R, T, T, T, T, T]),
         Concat_Res_Op         => (Expression, 3, [T, T, G, T, T, T]),
         Mod_Op                => (Expression, 3, [T, T, G, T, T, T]),
         Notify_Op             => (Expression, 2, [S, T, T, T, T, T]),
         Size_Of_Op            => (Expression, 1, [S, T, T, T, T, T]),
         Index_Op              => (Expression, 3, [T, T, G, T, T, T]),
         Match_Op              => (Expression, 6, [T, B, T, B, T, T]),
         Create_DWord_Field_Op => (Expression, 3, [T, T, N, T, T, T]),
         Create_Word_Field_Op  => (Expression, 3, [T, T, N, T, T, T]),
         Create_Byte_Field_Op  => (Expression, 3, [T, T, N, T, T, T]),
         Create_Bit_Field_Op   => (Expression, 3, [T, T, N, T, T, T]),
         Object_Type_Op        => (Expression, 1, [I, T, T, T, T, T]),
         Create_QWord_Field_Op => (Expression, 3, [T, T, N, T, T, T]),
         LAnd_Op               => (Expression, 2, [T, T, T, T, T, T]),
         LOr_Op                => (Expression, 2, [T, T, T, T, T, T]),
         LNot_Op               => (Expression, 1, [T, T, T, T, T, T]),
         LEqual_Op             => (Expression, 2, [T, T, T, T, T, T]),
         LGreater_Op           => (Expression, 2, [T, T, T, T, T, T]),
         LLess_Op              => (Expression, 2, [T, T, T, T, T, T]),
         To_Buffer_Op          => (Expression, 2, [T, G, T, T, T, T]),
         To_Decimal_String_Op  => (Expression, 2, [T, G, T, T, T, T]),
         To_Hex_String_Op      => (Expression, 2, [T, G, T, T, T, T]),
         To_Integer_Op         => (Expression, 2, [T, G, T, T, T, T]),
         To_String_Op          => (Expression, 3, [T, T, G, T, T, T]),
         Copy_Object_Op        => (Expression, 2, [T, I, T, T, T, T]),
         Mid_Op                => (Expression, 4, [T, T, T, G, T, T]),
         Return_Op             => (Expression, 1, [T, T, T, T, T, T]),
         Cond_Ref_Of_Op        => (Expression, 2, [I, G, T, T, T, T]),
         Create_Field_Op       => (Expression, 4, [T, T, T, N, T, T]),
         Load_Table_Op         => (Expression, 6, [T, T, T, T, T, T]),
         Load_Op               => (Expression, 2, [N, G, T, T, T, T]),
         Stall_Op              => (Expression, 1, [T, T, T, T, T, T]),
         Sleep_Op              => (Expression, 1, [T, T, T, T, T, T]),
         Acquire_Op            => (Expression, 2, [S, W, T, T, T, T]),
         Signal_Op             => (Expression, 1, [S, T, T, T, T, T]),
         Wait_Op               => (Expression, 2, [S, T, T, T, T, T]),
         Reset_Op              => (Expression, 1, [S, T, T, T, T, T]),
         Release_Op            => (Expression, 1, [S, T, T, T, T, T]),
         From_BCD_Op           => (Expression, 2, [T, G, T, T, T, T]),
         To_BCD_Op             => (Expression, 2, [T, G, T, T, T, T]),
         Unload_Op             => (Expression, 1, [S, T, T, T, T, T]),
         Fatal_Op              => (Expression, 3, [B, D, T, T, T, T]),
         Region_Op             => (Expression, 4, [N, B, T, T, T, T]),
         Mutex_Op              => (Expression, 2, [N, B, T, T, T, T]),
         Event_Op              => (Expression, 1, [N, T, T, T, T, T]),
         Alias_Op              => (Expression, 2, [N, N, T, T, T, T]),
         Name_Op               => (Expression, 2, [N, T, T, T, T, T]),
         Data_Region_Op        => (Expression, 4, [N, T, T, T, T, T]),
         External_Op           => (Expression, 3, [N, B, B, T, T, T]),

         Zero_Op | One_Op | Ones_Op | Byte_Prefix | Word_Prefix | DWord_Prefix | QWord_Prefix | String_Prefix
           | Local0_Op .. Local7_Op | Arg0_Op .. Arg6_Op
           | Revision_Op | Debug_Op | Timer_Op
           | Continue_Op | Noop_Op | Break_Op | Break_Point_Op
           | Scope_Op | Buffer_Op | Package_Op | Var_Package_Op | Method_Op
           | If_Op | Else_Op | While_Op
           | Field_Op | Index_Field_Op | Bank_Field_Op
           | Device_Op | Processor_Op | Power_Resource_Op | Thermal_Zone_Op =>
            (Form => Structured, others => <>),

         others => (others => <>)];

end AML.Opcodes;
