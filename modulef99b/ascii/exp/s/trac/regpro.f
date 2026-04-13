      SUBROUTINE REGPRO(X,Y,NP,A,REG2)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT:  CALCULER LES COEFICIENTS DE LA REGRESSION PROPORTIONNELLE 
C     ---       
C     CALCUL DU COEFFICIENT A DE LA DROITE :  Y = AX
C     OBTENUE PAR REGRESSION LINEAIRE AU MILIEU D UN NUAGE DE POINTS
C     X(I),Y(I),I=1,NP
C   PARAMETRES D ENTREE
C      X    : TABLEAU DES ABSCISSES DES NP POINTS DU NUAGE
C      Y    : TABLEAU DES ORDONNEES DES NP POINTS DU NUAGE
C      NP   : NOMBRE DE POINTS DU NUAGE
C   PARAMETRES DE SORTIE
C      A    : COEFFICIENT DIRECTEUR DE LA DROITE DE REGRESSION
C      REG2 : COEFFICIENT DE REGRESSION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : S. NAILI - LMP -  JUIN 1989
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
C   
      REAL      X(NP),Y(NP)
      REAL      SX,SY,SX2,SXY,REG2,A
      INTEGER   NP,I
C
      SX   = X(1)
      SX2  = X(1)*X(1)
      SY   = Y(1)
      SY2  = Y(1)*Y(1)
      SXY  = X(1)*Y(1) 
C
      DO 1 I = 2,NP
        SX   = SX+X(I)
        SX2  = SX2+X(I)*X(I)
        SY   = SY+Y(I)
        SY2  = SY2+Y(I)*Y(I)
        SXY  = SXY+X(I)*Y(I)
1     CONTINUE
C
      R1   = SXY*SXY 
      R2   = SX2*SY2
C
      A    = SXY /  SX2
      REG2 = R1/R2
C
      RETURN
      END
