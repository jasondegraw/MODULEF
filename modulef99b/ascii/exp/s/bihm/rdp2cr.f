      SUBROUTINE RDP2CR(X,Y,N,AE,LONG)
C *************************************
C *                                   *
C *         SOUS-PROGRAMME  RDP2CR    *
C *         ----------------------    *
C *                                   *
C *************************************
C ......................................................................
C     BUT:
C     ---
C         CALCUL DES MATRICES ELEMENTAIRES POUR UN PROBLEME DE DIRICHLET
C         INTERPOLATION  P2  ISOPARAMETRIQUE
C ----------------------------------------------------------------------
C     LES PARAMETRES:
C     ---------------
C     X(I),Y(I): COORDONNEES DU I-EME POINT
C     N        : DIMENSION  DES VECTEURS X,Y  (ICI 6)
C     AE       : MATRICE ELEMENTAIRE SYMETRIQUE DONT SEULE LA PARTIE
C                TRIANGULAIRE SUPERIEURE EST STOCKEE.
C     LONG     : DIMENSION DE LA MATRICE (ICI 21)
C ----------------------------------------------------------------------
C     PROGRAMMEUR: MARINA  VIDRASCU      ** IRIA **
C     VERSION AVRIL  1978
C ----------------------------------------------------------------------
C
C
C
      DIMENSION  AE(21),X(6),Y(6),DELTA(3),DEL11(3),DEL12(3),DEL22(3),
     +           DF11(3),DF12(3),DF21(3),DF22(3),DPX(3,6),DPY(3,6)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA DPX/ -1.0,1.0,-1.0,  2*1.0,-1.0, 4*0.0,-2.0,2.0,
     +         0.0,2*2.0,  0.0,2*-2.0 /
      DATA DPY/ -1.0,1.0,-1.0,  3*0.0,  -1.0,2*1.0, 2*-2.0,0.0,
     +         2*2.0,0.0,  2.0,-2.0,0.0 /
  100 FORMAT(' ERREUR:LA TAILLE DE LA MATRICE ELEMENTAIRE EST',I4,
     +       ' AU LIEU DE:',I4/)
C
C     DPX:VALEUR DE LA DERIVEE PAR RAPPORT A X AUX NOEUDS MILIEU DE
C         COTE,SUR LE TRIANGLE DE REFERENCE
C     DPY:MEME CHOSE AVEC DERIVEE PAR RAPPORT A Y
C
C     FORMULE D'INTEGRATION  NUMERIQUE UTILISANT LES MILIEUX DES COTES
C     EXACTE POUR LES POLYNOMES DE DEGRE DEUX
C
      X21=X(2)-X(1)
      X31=X(3)-X(1)
      X41=X(4)-X(1)
      X42=X(4)-X(2)
      X54=X(5)-X(4)
      X61=X(6)-X(1)
      X63=X(6)-X(3)
      X65=X(6)-X(5)
C
C
      Y21=Y(2)-Y(1)
      Y31=Y(3)-Y(1)
      Y41=Y(4)-Y(1)
      Y42=Y(4)-Y(2)
      Y54=Y(5)-Y(4)
      Y61=Y(6)-Y(1)
      Y63=Y(6)-Y(3)
      Y65=Y(6)-Y(5)
C
      DF11(1)=2.0*Y54+Y61+Y63
      DF11(2)=2.0*Y54-Y61-Y63
      DF11(3)=Y31
C
      DF12(1)=-Y21
      DF12(2)= 2.0*Y65+Y41+Y42
      DF12(3)=(2.0*Y65-Y41-Y42)
C
      DF21(1)=-(2.0*X54+X61+X63)
      DF21(2)=-(2.0*X54-X61-X63)
      DF21(3)=-X31
C
      DF22(1)=X21
      DF22(2)=-(2.0*X65+X41+X42)
      DF22(3)=-(2.0*X65-X41-X42)
      DO 1 I=1,3
           DELTA(I)=(DF11(I)*DF22(I)-DF12(I)*DF21(I))*6.0
           DEL11(I)=(DF11(I)*DF11(I)+DF21(I)*DF21(I))/DELTA(I)
           DEL22(I)=(DF12(I)*DF12(I)+DF22(I)*DF22(I))/DELTA(I)
           DEL12(I)=(DF11(I)*DF12(I)+DF21(I)*DF22(I))/DELTA(I)
    1 CONTINUE
C
      L=0
      DO 2 J=1,6
      DO 2 I=1,J
         L=L+1
         AE(L)=0.0
         DO 3 K=1,3
          AE(L)=AE(L)+DPX(K,I)*DPX(K,J)*DEL11(K)+(DPX(K,I)*DPY(K,J)
     +              +DPX(K,J)*DPY(K,I))*DEL12(K)+DPY(K,I)*DPY(K,J)*
     +              DEL22(K)
    3    CONTINUE
    2 CONTINUE
      IF(L.EQ.LONG) RETURN
      WRITE (IMPRIM,100) LONG,L
      STOP
      END
