------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher (playback + safe ffprobe/frame-grab/WebVTT enterprise
--  pipeline ops) and com.cubit-os.video.playback outlet for video.app.
------------------------------------------------------------------------------
pragma Ada_2022;
with Video_Model;

package Video_CCL is
   procedure Dispatch
     (M        : in out Video_Model.Player_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean);

   function Playback_Payload (M : Video_Model.Player_State) return String;
end Video_CCL;
