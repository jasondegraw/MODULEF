      SUBROUTINE CNBSD(NUMAT,KDIC,LNUM,NDSD)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP CNBSD
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     CALCUL DU NOMBRE DE SOUS DOMAINES
C PARAMETRES D ENTREE
C     NUMAT -TABLEAU CONTENANT LES DIFFERENTS NUMEROS
C     KDIC -TABLEAU ANNEXE DE TRAVAIL
C     LNUM -LONGUEUR DE NUMAT
C PARAMETRES DE SORTIE
C     NDSD -NOMBRE DE SOUS DOMAINES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C PROGRAMMEUR: MARROCCO.A  IRIA.LABORIA     JAN 1978
C
C ......................................................................
      DIMENSION NUMAT(*),KDIC(*)
      NDSD=1
      KDIC(1)=NUMAT(1)
      DO 1 I=2,LNUM
      IND=NUMAT(I)
      DO 2 J=1,NDSD
      IF(IND.EQ.KDIC(J)) GOTO 1
    2 CONTINUE
      NDSD=NDSD+1
      KDIC(NDSD)=IND
    1 CONTINUE
      END
