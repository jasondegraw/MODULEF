      SUBROUTINE CALAL2(AL2,S,NU,LL,NUT,JT)
C               S.P. CALAL2
C               -----------
C BUT DU S.P. :
C -------------
C CALCULER LA CONTRIBUTION D'UN TRIANGLE AUX PRODUITS SCALAIRES
C L2 DES FONCTIONS DE BASE
C PARAMETRES D'ENTREE :
C ---------------------
C JT=NUMERO DU TRIANGLE
C S,NU,LL=TABLEAUX ASSOCIES AU MAILLAGE
C PARAMETRES DE SORTIE :
C ----------------------
C AL2=SOUS-MATRICE DES PRODUITS ACALAIRES L2
C NUT : NUT(K)=NU(K,JT),K=1,...,6
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : FRANCOIS THOMASSET . LABORIA .SEPTEMBRE 1979 .
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION USCOT2,AL2,TX,TY,AIRE,US3
      DIMENSION S(*),NU(6,*),LL(*),NUT(*),IP(3),X(3),Y(3),
     +USCOT2(3),AL2(6,*)
      DATA IP/2,3,1/
      US3=1.D0/3.D0
      DO 1 K = 1 , 3
      I=NU(K,JT)
      NUT(K)=I
      I2=LL(I)*2
      X(K)=S(I2-1)
      Y(K)=S(I2  )
    1 NUT(K+3)=NU(K+3,JT)
      AIRE=.5D0*(X(1)*Y(2)-X(2)*Y(1)
     +         + X(2)*Y(3)-X(3)*Y(2)
     +         + X(3)*Y(1)-X(1)*Y(3)  )
      DO 2 K = 1 , 3
      KP=IP(K)
      TX=X(KP)-X(K)
      TY=Y(KP)-Y(K)
    2 USCOT2(K)=US3/(TX*TX+TY*TY)
      DO 3 K = 1 , 3
      KP=IP(K)
      KPP=IP(KP)
      AL2(K,K)=AIRE*(USCOT2(K)+USCOT2(KPP))
      AL2(K,KPP)=-AIRE*USCOT2(KPP)
      AL2(K,KP)=-AIRE*USCOT2(K)
    3 AL2(K+3,K+3)=AIRE*USCOT2(K)
      END
