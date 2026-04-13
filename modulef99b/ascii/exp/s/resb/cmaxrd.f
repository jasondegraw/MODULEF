      SUBROUTINE CMAXRD(MBCL5,NOEUD,NDLLE,VAL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        SP  CMAXRD
C                        ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT:  RECHERCHE DE L INDICE  KMAX  DU COEFFICIENT LE PLUS GRAND DE LA
C  ----  RELATION LINEAIRE . PERMUTATION POUR AMENER CETTE VALEUR EN
C        PREMIERE POSITION  DE  LA R.L  .
C        VERSION DOUBLE PRECISION
C
C  PARAMETRES D'ENTREE:
C  --------------------
C  NOEUD:NO DES N NOEUDS DE LA RELATION  LINEAIRE
C  NDLLE:NO GLOBAL  DES D.L DE LA RELATION  LINEAIRE
C  MBCL5:TABLEAU DES NOS INTERESSES DANS LA S.D
C        NTRL,(NO NOEUD,NO D.L,I=1,NTRL) NTRL:NBRE DE TERMES DE LA R.L
C  VAL  :LES N COEFFICIENTS DE LA RELATION LINEAIRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :A.PERRONNET  LAN 189 ET  IRIA   PARIS  OCTOBRE 1977
C ......................................................................
      DOUBLE PRECISION VAL,VALMAX,X,DABS
      DIMENSION NOEUD(*),NDLLE(*),VAL(*),MBCL5(*)
C
      NTRL=MBCL5(1)
      VALMAX=0.D0
              DO 1 I=1,NTRL
              X=DABS(VAL(I))
              IF (X.LE.VALMAX) GOTO 1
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
