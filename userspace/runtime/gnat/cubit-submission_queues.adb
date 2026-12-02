------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Submission_Queues with SPARK_Mode is

   procedure Submit
     (C : in out Client; Ring : in out Submissions.Ring;
      Tag : Token; Item : Request) is
   begin
      Submissions.Push (C.Requests, Ring, (Tag => Tag, Item => Item));
      C.Pending := C.Pending + 1;
   end Submit;

   procedure Reap
     (C : in out Client; Ring : Completions.Ring;
      Answer : out Completion; OK : out Boolean) is
   begin
      Completions.Take (C.Answers, Ring, Answer);
      OK := C.Pending > 0;
      if OK then
         C.Pending := C.Pending - 1;
      end if;
   end Reap;

   procedure Accept_Taken
     (C : in out Client; Value : Submissions.Index; OK : out Boolean) is
   begin
      Submissions.Accept_Consumed (C.Requests, Value, OK);
   end Accept_Taken;

   procedure Take
     (S : in out Server; Ring : Submissions.Ring; Item : out Submission) is
   begin
      Submissions.Take (S.Requests, Ring, Item);
      S.Owed := S.Owed + 1;
   end Take;

   procedure Complete
     (S : in out Server; Ring : in out Completions.Ring;
      Tag : Token; Answer : Result) is
   begin
      Completions.Push (S.Answers, Ring, (Tag => Tag, Answer => Answer));
      S.Owed := S.Owed - 1;
   end Complete;

   procedure Accept_Reaped
     (S : in out Server; Value : Completions.Index; OK : out Boolean) is
   begin
      Completions.Accept_Consumed (S.Answers, Value, OK);
   end Accept_Reaped;

   procedure Lemma_Round_Trip_Preserves_Token_And_Payload
     (Sub_Origin   : Submissions.Index;
      Comp_Origin  : Completions.Index;
      Sub_Ring_In  : Submissions.Ring;
      Comp_Ring_In : Completions.Ring;
      Tag          : Token;
      Item         : Request;
      Reply        : Result)
   is
      C : Client :=
        (Requests => Submissions.New_Producer (Sub_Origin),
         Answers  => Completions.New_Consumer (Comp_Origin),
         Pending  => 0);
      S : Server :=
        (Requests => Submissions.New_Consumer (Sub_Origin),
         Answers  => Completions.New_Producer (Comp_Origin),
         Owed     => 0);
      Sub_Ring  : Submissions.Ring := Sub_Ring_In;
      Comp_Ring : Completions.Ring := Comp_Ring_In;
      Taken     : Submission;
      Reaped    : Completion;
      OK        : Boolean;
   begin
      Submit (C, Sub_Ring, Tag, Item);
      Submissions.Accept_Produced (S.Requests, C.Requests.Produced, OK);
      pragma Assert (OK);
      pragma Assert (Can_Take (S));
      Take (S, Sub_Ring, Taken);
      pragma Assert (Taken.Tag = Tag and then Taken.Item = Item);
      Complete (S, Comp_Ring, Taken.Tag, Reply);
      Completions.Accept_Produced (C.Answers, S.Answers.Produced, OK);
      pragma Assert (OK);
      Reap (C, Comp_Ring, Reaped, OK);
      pragma Assert (OK);
      pragma Assert (Reaped.Tag = Tag and then Reaped.Answer = Reply);
      pragma Assert (C.Pending = 0 and then S.Owed = 0);
   end Lemma_Round_Trip_Preserves_Token_And_Payload;

end CuBit.Submission_Queues;
