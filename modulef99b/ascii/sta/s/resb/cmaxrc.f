      SUBROUTINE CMAXRC(MBCL5,NOEUD,NDLLE,VAL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        SP  CMAXRC
C                        ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT:  RECHERCHE DE L INDICE  KMAX  DU COEFFICIENT LE PLUS GRAND DE LA
C  ----  RELATION LINEAIRE . PERMUTATION POUR AMENER CETTE VALEUR EN
C        PREMIERE POSITION  DE  LA R.L  .
C        VERSION COMPLEXE SIMPLE PRECISION 
C
C  PARAMETRES D'ENTREE:
C  --------------------
C  NOEUD:NO DES N NOEUDS DE LA RELATION  LINEAIRE
C  NDLLE:NO GLOBAL  DES D.L DE LA RELATION  LINEAIRE
C  MBCL5:TABLEAU DES NOS INTERESSES DANS LA S.D
C        NTRL,(NO NOEUD,NO D.L,I=1,NTRL) NTRL:NBRE DE TERMES DE LA R.L
C  VAL  :LES N COEFFICIENTS DE LA RELATION LINEAIRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC   1994    TEL : 93 74 94 71
C  D'APRES     : CMAXRD 
C ......................................................................
      COMPLEX VAL,VALMAX,X,CABS
      DIMENSION NOEUD(*),NDLLE(*),VAL(*),MBCL5(*)
C
      NTRL=MBCL5(1)
      VALMAX=CMPLX(0.,0.)
              DO 1 I=1,NTRL
              X=VAL(I)
              IF (ABS(X).LE.ABS(VALMAX)) GOTO 1
              KMAX=I
              VALMAX=X
    1         CONTINUE
C
      X=VAL(1)
      VAL(1)=VAL(KMAX)
      VAL(KMAX)=X
      NO=NOEUD (1)
      NOEUD(1)=NOEUD(KMAX)
      NOEUD (KMAX) =NO
      NO=NDLLE(1)
      NDLLE(1)=NDLLE(KMAX)
      NDLLE(KMAX)=NO
          DO 2 I=1,2
          NO=MBCL5(1+I)
          MBCL5(1+I)=MBCL5(2*KMAX-1+I)
          MBCL5(2*KMAX-1+I)=NO
    2     CONTINUE
C
      END
