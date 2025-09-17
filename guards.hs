
note :: Double -> (Integer, String)
note x | x <= 100     && x > grenze2 = (1, "Sehr gut")
       | x <= grenze2 && x > grenze3 = (2, "Gut")
       | x <= grenze3 && x > grenze4 = (3, "Befriedigend")
       | x <= grenze4 && x > 49      = (4, "Ausreichend")
       | otherwise                   = (5, "Nicht ausreichend")
       where 
        grenze2 = 100     - (50/4)
        grenze3 = grenze2 - (50/4)
        grenze4 = grenze3 - (50/4)

tax :: Double -> Double 
tax s | s <= 10000              = 0
      | s > 10000 && s <= 30000 = (s - 10000)  * 0.1
      | s > 30000 && s <= 70000 = ((s - 30000) * 0.2) + (20000 * 0.1)
      | otherwise               = ((s - 70000) * 0.3) + (40000 * 0.2) + (20000 * 0.1) 