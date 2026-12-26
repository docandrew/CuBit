pragma Ada_2022;

package body Ring_Fixture is
   procedure Reset is
   begin
      Client_Region := [others => 0];
      Server_Region := [others => 0];
      Accept_Count := 0;
      Reply_Count := 0;
      Close_Count := 0;
      Wake_Count := 0;
      Wait_Count := 0;
      Last_Arena_Bytes := 0;
      Peer_Alive := True;
      On_Idle := null;
   end Reset;
end Ring_Fixture;
