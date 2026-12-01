with Config_Object_Receiver;
with Config_Object_Replies;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Messages;

--  The native instance: its deferred Set or definition reply is a reply
--  handle (CuBit.Handles.IPC.Save_Reply); this instance has one owning thread.
package Config_Object_Native is new Config_Object_Receiver
  (Reply_Handle => CuBit.Handles.Reply,
   Loan_Handle => CuBit.Handles.Memory_Objects.Memory,
   Take_Loan => Config_Object_Replies.Take_Loan,
   Release_Loan => Config_Object_Replies.Release_Loan,
   Save_Reply => Config_Object_Replies.Save,
   Send_Saved_Reply => CuBit.Messages.replyCap,
   Send_Current_Reply => CuBit.Messages.reply);
