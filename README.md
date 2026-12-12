splitByCoast
       Zone Raw  ----------------------->  Zone Coast ⊗ Zone Inland
          |                                           |
          |                                           | applyUmigyo ⊗ applyInland
          | directAudit                               v
          |                                Zone UmigyoBound ⊗ Zone InlandBound
          |                                           |
          v                                           | sumMetrics
     AreaBalance  <===================================+
                       (厳密に可換: 合計 13,942 ha 保存)



Coast ⊗ Inland  ------- (applyU ⊗ applyI) ------->  UmigyoB ⊗ InlandB
         |                                                    |
         | (refineU . applyU) ⊗ (refineI . applyI)            | (refineU ⊗ refineI)
         v                                                    v
  RefinedU ⊗ RefinedI  <========== (一致・可換) =========  RefinedU ⊗ RefinedI



Zone UmigyoBound ⊗ Zone InlandBound  ---- swap ---->  Zone InlandBound ⊗ Zone UmigyoBound
                   |                                                     |
                   | evalUmigyoFirst                                     | evalFreeFirst
                   | (海業優先が隣接へ波及:                               | (非接触VR・無弾・時間分割で
                   |  自由面積 -764 ha 減少)                              |  波及圧縮＋沿岸 +382 ha 回復)
                   v                                                     v
           Summary (Usable: 2,362 ha)  ============= ≠ =============> Summary (Usable: 3,317 ha)
                                         非可換ギャップ ΔA = +955 ha
