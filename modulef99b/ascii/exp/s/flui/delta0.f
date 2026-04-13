      SUBROUTINE DELTA0(NT,K,NU,LL,VX,VY,FX,FY,UN,UT,FNK)
C **********************************************************************
C
C  BUT : REMPLIR LES TABLEAUX UN,UT ET CALCULER FNK .
C  -----
C
C  PE :
C  ----
C  NT : NO DU TRIANGLE CONSIDERE
C  K : NO DE L'ARETE ADJACENTE A L'AUTRE TRIANGLE
C  NU,LL : CF. NSNCST OU NSNCEV
C  VX,VY : TAB. CONTENANT LA VITESSE AUX NOEUDS MILIEUX
C  FX,FY : IDEM POUR LA FORCE
C
C  PS :
C  ----
C  UN,UT : TAB. DE DIMENSION 3 CONTENANT LES COMPOSANTES NORMALES
C          ET TANGENTES DE LA VITESSE AUX NOEUDS MILIEUX
C  FNK : COMPOSANTE NORMALE DE LA FORCE AU MILIEU DE L'ARETE K
C
C **********************************************************************
C
C  PROGRAMMEUR :  PH. CAUSSIGNAC , EPFL , OCTOBRE 1983 .
C  -------------
C **********************************************************************
      DIMENSION VX(*),VY(*),FX(*),FY(*),UN(*),UT(*),NU(6,*),LL(*)
      DOUBLE PRECISION BIDON,ANX,ANY,ATX,ATY,EPS
      COMMON /COMMAT/ BIDON(41),ANX(3),ANY(3),ATX(3),ATY(3),EPS(3),
     +                XX(6)
C
C     CALCUL DE (F,NK)
C
      II = NU(3+K,NT)
      II = - LL(II)
      FNK = FX(II)*ANX(K) + FY(II)*ANY(K)
C
C     CALCUL DES COMPOSANTES NORMALES ET TANGENTES DE LA VITESSE
C
      DO 10 I=1,3
         II = NU(3+I,NT)
         II = - LL(II)
         UN(I) = VX(II)*ANX(I) + VY(II)*ANY(I)
         UT(I) = (VX(II)*ATX(I) + VY(II)*ATY(I)) * EPS(I)
   10 CONTINUE
      END
