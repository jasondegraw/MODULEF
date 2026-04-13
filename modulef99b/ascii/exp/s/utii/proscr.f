      REAL FUNCTION PROSCR(X,Y,NTDL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      FONCTION PROSCR
C                      ---------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : PRODUIT SCALAIRE DE 2 VECTEURS X Y REELS SIMPLE PRECISION
C ----- DE NTDL COMPOSANTES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LABO ANALYSE NUMERIQUE ET IRIA PARIS  12/79
C ......................................................................
      DOUBLE PRECISION S
      DIMENSION X(*),Y(*)
C
      S=0.D0
            DO 1 I=1,NTDL
            S=S+X(I)*Y(I)
    1       CONTINUE
      PROSCR=S
C
      END
