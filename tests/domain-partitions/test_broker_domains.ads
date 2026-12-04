pragma Ada_2022;
pragma SPARK_Mode (On);
with CuBit.Broker_Domains;

package Test_Broker_Domains is new CuBit.Broker_Domains
  (Ceiling        => Natural,
   Empty_Ceiling  => 0,
   Max_Partitions => 4);
