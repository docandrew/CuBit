------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;
with CuBit.Introductions;

package body CuBit.Camera.Client is

   package M renames CuBit.Messages;
   use type M.Call_Ending;

   Late_Started : Boolean := False;
   Late_Pending : H.Endpoint := H.No_Endpoint;
   Late_Flag    : Unsigned_32 := 0 with Atomic;

   procedure Memory_Barrier is
   begin
      System.Machine_Code.Asm ("mfence", Clobber => "memory", Volatile => True);
   end Memory_Barrier;

   procedure On_Camera_Arrived (Value : CuBit.Introductions.Endpoint) is
   begin
      if H.Valid (Value) then
         Late_Pending := Value;
         Memory_Barrier;
         Late_Flag := 1;
      end if;
   end On_Camera_Arrived;

   procedure Sync_Late (S : in out Session) is
   begin
      if S.Uses_Late and then Late_Flag = 1 then
         Memory_Barrier;
         S.EP := Late_Pending;
         Late_Flag := 2;
         S.Just_Arrived := True;
      end if;
   end Sync_Late;

   function Decode_Error (Raw : Unsigned_64) return Outcome_Kind is
   begin
      if Raw = CP.Err_No_Camera then
         return No_Camera;
      elsif Raw = CP.Err_Bad_Buffer then
         return Bad_Buffer;
      elsif Raw = CP.Err_Too_Many then
         return Too_Many_Sessions;
      elsif Raw = CP.Err_Bad_Session then
         return Bad_Session;
      elsif Raw = CP.Err_Hardware_Fail then
         return Hardware_Failed;
      elsif Raw = CP.Err_Unsupported then
         return Unsupported;
      elsif Raw = CP.Err_Unauthorized then
         return Unauthorized;
      else
         return Protocol_Error;
      end if;
   end Decode_Error;

   function Describe (O : Outcome_Kind) return String is
   begin
      case O is
         when Done                => return "OK";
         when Service_Unavailable => return "Camera service unavailable";
         when Timed_Out           => return "Camera service timed out";
         when No_Camera           => return "No camera attached";
         when Bad_Buffer          => return "Invalid camera frame buffer";
         when Too_Many_Sessions   => return "Camera busy (too many apps)";
         when Bad_Session         => return "Camera session expired";
         when Hardware_Failed     => return "Camera hardware error";
         when Unsupported         => return "Unsupported camera mode";
         when Unauthorized        => return "Camera permission denied";
         when Protocol_Error      => return "Camera protocol error";
      end case;
   end Describe;

   procedure Bind
     (S         : in out Session;
      Present   : Boolean;
      Endpoint  : H.Endpoint;
      Late_Name : String := "camera")
   is
      Started : Boolean := False;
   begin
      S.Just_Arrived := False;
      if Present and then H.Valid (Endpoint) then
         S.EP := Endpoint;
         S.Uses_Late := False;
      elsif Late_Name'Length > 0 and then CuBit.Introductions.Awaitable (Late_Name) then
         S.Uses_Late := True;
         if not Late_Started then
            Late_Started := True;
            CuBit.Introductions.In_Background
              (Late_Name, On_Camera_Arrived'Access, Started);
            if not Started then
               Late_Started := False;
            end if;
         end if;
      else
         S.EP := H.No_Endpoint;
         S.Uses_Late := False;
      end if;
   end Bind;

   function Available (S : in out Session) return Boolean is
   begin
      Sync_Late (S);
      return H.Valid (S.EP);
   end Available;

   function Consume_Just_Arrived (S : in out Session) return Boolean is
   begin
      Sync_Late (S);
      if S.Just_Arrived then
         S.Just_Arrived := False;
         return True;
      end if;
      return False;
   end Consume_Just_Arrived;

   procedure Call_Op
     (S           : in out Session;
      Op          : CP.Op_Kind;
      Words       : M.MessageWords := [others => 0];
      Word_Count  : Unsigned_8 := 0;
      Reply_Words : out M.MessageWords;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CP.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := Service_Unavailable;
      if not Available (S) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := Words;
      Tag := M.capCall (S.EP, Msg, M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      Reply_Words := Msg.words;
      case M.Ending_Of (Tag) is
         when M.Call_Answered =>
            if Tag.label = CP.Reply_OK then
               Outcome := Done;
            elsif Tag.label = CP.Reply_Err then
               Outcome := Decode_Error (Msg.words (0));
            else
               Outcome := Protocol_Error;
            end if;
         when M.Call_Timed_Out =>
            Outcome := Timed_Out;
         when others =>
            Outcome := Service_Unavailable;
      end case;
   end Call_Op;

   procedure Get_Privacy_Status
     (S           : in out Session;
      Snapshot    : out Privacy_Snapshot;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Snapshot := (others => <>);
      Call_Op
        (S, CP.Kind_Privacy_Status,
         Word_Count  => 0,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      if Outcome = Done then
         declare
            Flags : constant Unsigned_64 := Reply_W (0);
         begin
            Snapshot :=
              (Camera_Present => (Flags and CP.Flag_Camera_Present) /= 0,
               Streaming      => (Flags and CP.Flag_Streaming) /= 0,
               Privacy_LED_On => (Flags and CP.Flag_Privacy_LED_On) /= 0,
               Active_Count   => Natural (Unsigned_64'Min (64, Reply_W (1))),
               Total_Frames   => Reply_W (2),
               Generation     => Reply_W (3));
         end;
      end if;
   end Get_Privacy_Status;

end CuBit.Camera.Client;
