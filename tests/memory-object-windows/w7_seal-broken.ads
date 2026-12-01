-- W7's broken variants. Early_Count: a mapping's writable count falls at
-- its PTE edit, before the flush. RW_After_Seal: Map RW ignores Sealed.
-- RX_Unsealed: Map RX needs only that no writable mapping is counted.
package W7_Seal.Broken with SPARK_Mode => Off is
   type Variant is (Early_Count, RW_After_Seal, RX_Unsealed);
   generic
      V : Variant;
   procedure Apply (S : in out State; T : Step);
end W7_Seal.Broken;
