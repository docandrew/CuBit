pragma Ada_2022;
pragma SPARK_Mode (On);
with CuBit.Domain_Partitions;

package Test_Partitions is new CuBit.Domain_Partitions
  (Element        => Natural,
   Empty_Element  => 0,
   Max_Partitions => 8);
