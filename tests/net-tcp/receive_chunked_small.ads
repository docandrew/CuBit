pragma SPARK_Mode (On);
with Pool_Small;
with Chunked_Receive_Queue;
package Receive_Chunked_Small is new Chunked_Receive_Queue
  (Chunks => Pool_Small, Max_Chunks => 8);
