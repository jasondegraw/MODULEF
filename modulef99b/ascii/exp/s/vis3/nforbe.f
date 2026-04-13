      FUNCTION NFORBE(X1,X2)
C ************************************************************
C CALCUL DU FORMAT BENSON
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      XL=AMAX1(ABS(X1),ABS(X2))
      NF=-2
      IF(XL.GT.0.005) NF=3
      IF(XL.GT.1.) NF=2
      IF(XL.GT.10.) NF=1
      IF(XL.GT.100.) NF=-1
      IF(XL.GT.100000.) NF=-2
      NFORBE=NF
      END
