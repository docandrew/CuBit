------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The reply label (CuBit.Filesystems REPLY_*) for volume admission and
--  VFS backend IPC outcomes, proved (SPARK): success and only success is
--  REPLY_OK.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with CuBit.Filesystems; use CuBit.Filesystems;
with Volume_Admission; use Volume_Admission;

package Fs_Reply_Labels with SPARK_Mode is

   --  A volume a request names that is not admitted (ensureVolume): one
   --  whose device is not there (no driver attached it, or it offered
   --  none) is unavailable; any other failure is the device's or its
   --  filesystem's.
   function Admission_Label (Result : Admission_Result) return Unsigned_32 is
     (case Result is
        when Admitted => REPLY_OK,
        when Provider_Not_Ready | No_Device => REPLY_VOLUME_UNAVAILABLE,
        when Insufficient_Resources | Grant_Rejected | Invalid_Session
           | Device_Error | Invalid_Description
           | Unsupported_Filesystem | Invalid_Filesystem => REPLY_IO_ERROR)
     with Post => (Admission_Label'Result = REPLY_OK) = (Result = Admitted);

   --  A missing child name in OPEN_CHILD_DIRECTORY is reported as a plain
   --  error rather than REPLY_NOT_FOUND.
   function Child_Lookup_Label (Reply : Unsigned_32) return Unsigned_32 is
     (if Reply = REPLY_NOT_FOUND then REPLY_ERR else Reply)
     with Post => (Child_Lookup_Label'Result = REPLY_OK) = (Reply = REPLY_OK);

   --  Reading a directory's own attributes for Open_Directory / Rewind.
   function Directory_Object_Label (Reply : Unsigned_32) return Unsigned_32 is
     (if Reply = REPLY_OK then REPLY_OK
      elsif Reply = REPLY_OUT_OF_RANGE then REPLY_OUT_OF_RANGE
      elsif Reply = REPLY_WRONG_OBJECT_TYPE then REPLY_WRONG_OBJECT_TYPE
      else REPLY_IO_ERROR)
     with Post => (Directory_Object_Label'Result = REPLY_OK) = (Reply = REPLY_OK);

end Fs_Reply_Labels;
