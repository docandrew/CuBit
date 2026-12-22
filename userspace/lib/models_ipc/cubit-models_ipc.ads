------------------------------------------------------------------------------
--  CuBit.Models_IPC — Lightweight Strongly-Typed Client for models.svc
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Reusable least-privilege CCL.Objects IPC client so any CuBit desktop app
--  (mail.app, notes.app, etc.) can mint scoped single-task capabilities from
--  models.svc (email-spam-classifier@1, email-urgency@1, text-summarizer@1)
--  without holding raw network, filesystem, or model-control authority.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;

package CuBit.Models_IPC is
   Max_Short : constant := 128;
   Max_Text  : constant := 1_024;

   type Bounded_Short is record
      Data : String (1 .. Max_Short) := [others => ' '];
      Len  : Natural range 0 .. Max_Short := 0;
   end record;

   type Bounded_Text is record
      Data : String (1 .. Max_Text) := [others => ' '];
      Len  : Natural range 0 .. Max_Text := 0;
   end record;

   function Img (S : Bounded_Short) return String is (S.Data (1 .. S.Len));
   function Img (T : Bounded_Text) return String is (T.Data (1 .. T.Len));

   type Urgency_Level is (Urgency_Urgent, Urgency_Normal, Urgency_Low);

   type Spam_Outcome is record
      Ok         : Boolean := False;
      Is_Spam    : Boolean := False;
      Confidence : Natural := 0;
      Elapsed_Ms : Natural := 0;
      Zeroized   : Boolean := False;
      Provider   : Bounded_Short;
      Detail     : Bounded_Short;
   end record;

   type Urgency_Outcome is record
      Ok         : Boolean := False;
      Level      : Urgency_Level := Urgency_Normal;
      Confidence : Natural := 0;
      Elapsed_Ms : Natural := 0;
      Provider   : Bounded_Short;
      Detail     : Bounded_Short;
   end record;

   type Summary_Outcome is record
      Ok         : Boolean := False;
      Succeeded  : Boolean := False;
      Tokens     : Natural := 0;
      Elapsed_Ms : Natural := 0;
      Zeroized   : Boolean := False;
      Text       : Bounded_Text;
      Detail     : Bounded_Short;
   end record;

   --  Bind schemas and store the optional models.svc control endpoint.
   procedure Initialize
     (Models_EP : CuBit.Handles.Endpoint;
      Ok        : out Boolean);

   function Ready return Boolean;

   --  Mint email-spam-classifier@1 and classify an email via models.svc.
   procedure Classify_Email
     (Subject   : String;
      From_Addr : String;
      Body_Text : String;
      Res       : out Spam_Outcome);

   --  Mint email-urgency@1 and classify urgency via models.svc (requires GGUF).
   procedure Classify_Urgency
     (Subject   : String;
      From_Addr : String;
      Body_Text : String;
      Res       : out Urgency_Outcome);

   --  Mint text-summarizer@1 and summarize text via models.svc (requires GGUF).
   procedure Summarize_Text
     (Text : String;
      Res  : out Summary_Outcome);

   procedure Close;

end CuBit.Models_IPC;
