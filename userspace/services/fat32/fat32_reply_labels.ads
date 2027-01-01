------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Reply-label mapping from Fat32.Status to CuBit.Filesystems.REPLY_*.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with CuBit.Filesystems; use CuBit.Filesystems;
with Fat32;

package Fat32_Reply_Labels with SPARK_Mode is
   use type Fat32.Status;

   function Status_Label (S : Fat32.Status) return Unsigned_32 is
     (case S is
        when Fat32.Done | Fat32.Listing_End   => REPLY_OK,
        when Fat32.Not_Found                  => REPLY_NOT_FOUND,
        when Fat32.Exists                     => REPLY_ALREADY_EXISTS,
        when Fat32.Malformed                  => REPLY_MALFORMED_FILESYSTEM,
        when Fat32.Device_Error               => REPLY_IO_ERROR,
        when Fat32.Out_Of_Range               => REPLY_OUT_OF_RANGE,
        when Fat32.Range_Unsupported          => REPLY_FILE_RANGE_UNSUPPORTED,
        when Fat32.Capacity | Fat32.No_Space  => REPLY_NO_SPACE,
        when Fat32.Read_Only                  => REPLY_READ_ONLY,
        when Fat32.Is_Directory               => REPLY_IS_DIRECTORY,
        when Fat32.Not_Directory | Fat32.Wrong_Object => REPLY_WRONG_OBJECT_TYPE,
        when Fat32.Not_Empty                  => REPLY_NOT_EMPTY,
        when Fat32.Invalid_Name               => REPLY_ERR,
        when Fat32.Invalid_Move               => REPLY_INVALID_MOVE,
        when Fat32.Recovery_Required          => REPLY_RECOVERY_REQUIRED)
     with Post => (Status_Label'Result = REPLY_OK) =
                  (S = Fat32.Done or else S = Fat32.Listing_End);

end Fat32_Reply_Labels;
