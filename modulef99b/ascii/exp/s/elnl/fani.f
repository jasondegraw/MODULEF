      DOUBLE PRECISION FUNCTION FANI(M,A)
      DOUBLE PRECISION A
C
      IF (M.EQ.0) THEN
         FANI = (A-1.)**2*.25
      ELSE  IF (M.EQ.1) THEN
         FANI = (A-1.)*.5
      ELSE
         FANI = .5
      ENDIF
      END
