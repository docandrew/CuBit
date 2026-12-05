pragma Ada_2022;

procedure Clock_Publication.Sample
  (Time : out Nanoseconds; Success : out Boolean)
with SPARK_Mode
is
   Before   : Sequence_Number;
   Snapshot : Parameters;
   Now      : Counter_Ticks;
begin
   for Attempt in Read_Attempt loop
      Before := Sequence;
      if not Writing (Before) then
         Snapshot := Fields;
         Now := Counter;
         if Stable (Before, Sequence) then
            Convert (Snapshot, Now, Time, Success);
            return;
         end if;
      end if;
   end loop;
   Time := 0;
   Success := False;
end Clock_Publication.Sample;
