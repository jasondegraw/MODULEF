      DOUBLE PRECISION FUNCTION PROSCD(X,Y,NTDL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : PRODUIT SCALAIRE DE 2 VECTEURS X Y REELS DOUBLE PRECISION
C ---   DE NTDL COMPOSANTES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LABO ANALYSE NUMERIQUE ET IRIA PARIS  12/79
C ......................................................................
      DOUBLE PRECISION X,Y
      DIMENSION X(*),Y(*)
      PROSCD=0.D0
      DO 1 I=1,NTDL
         PROSCD=PROSCD+X(I)*Y(I)
    1 CONTINUE
      END
