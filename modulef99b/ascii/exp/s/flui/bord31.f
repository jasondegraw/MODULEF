      SUBROUTINE BORD31 (NOBO,ABOR,IDIA,NTDD,BTRA,BBOR,NOG1,
     +                   COEF,BDC45,BDC42)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       SP BORD31
C                       ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT:
C   ----
C       EFFECTUER LE PRODUIT MATRICIEL ABOR*BTRA, CALCULER LE RESIDU
C       ABOR*BTRA-BBOR-A*G1,  ET EFFECTUER L'OPERATION
C
C            BDC4(I)=BDC4(I) - SIGMA*RESIDU(I)/COEF(I)  POUR
C       UN NOEUD QUI N'EST PAS SUR L'AXE R0 ET BDC4(I)=0 SINON .
C
C    PARAMETRES D'ENTREE:
C    --------------------
C
C       NOBO:  \
C       ABOR:   \ \\\   CF COMMENTAIRES
C       IDIA:   / ///   DE BORD1 ET BORD2
C       NTDD:  /
C       BTRA:  TABLEAU DE DIMENSION NOE CONTENANT LA SOLUTION PSI.
C       BBOR:  TABLEAU CONSTRUIT PAR BORD2.
C       NOG1:  CF BORD1
C       COEF:  CONTIENT LES COEFFICIENTS DE LA MATR. DIAG. DE
C              LA FORME BIL.
C       BDC45:  PARAMETRE DE SORTIE EGALEMENT. 4 EME TABLEAU DE LA
C               SD BDCL DE NIVEAU 5.
C       BDC42:  PARAMETRE DE SORTIE EGALEMENT. 4 EME TABLEAU DE LA
C               SD BDCL DE NIVEAU 2.
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     Y. JACCARD , EPFL , AVRIL 80 .
C     MODIFICATIONS : PH. CAUSSIGNAC , EPFL , MARS 82 .
C ...................................................................
      DIMENSION NOBO(*),ABOR(*),IDIA(*),NTDD(*),BTRA(*),BBOR(*),
     +          NOG1(*),COEF(*),BDC45(*),BDC42(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /XALER/ IV,NPSI,X1(2),NOEB,XNU,SIGMA,X3(6)
  100 FORMAT(//' ERREUR DANS BORD31 : LE TERME DIAGONAL DE LA ',
     + 'MATRICE DE RIGIDITE DE PSI AU NOEUD',I5/20X,'VAUT ',G20.14)
      II=0
      DO 1 I=1,NOEB
      IF (NOBO(I).LT.0)  GO  TO  1
      II=II+1
      S=0.
      CONORM=ABOR(IDIA(I+1))
      IF(CONORM.GT.0.) GO TO 5
      WRITE (IMPRIM,100) NOBO(I),CONORM
      STOP
C
C     CONTRIBUTION DES TERMES A LA DROITE DE L'ELEMENT DIAGONAL:
C
    5 ID=NTDD(I)+1
      DO 2 J=1,ID
    2 S=S+ABOR(IDIA(I+1)+J-1)*BTRA(NOBO(I)+J-1)
C     CONTRIBUTION DES TERMES A LA GAUCHE DE L'ELEMENT DIAGONAL:
C     IG=NOMBRE DE CES TERMES.
      IF(I.EQ.1) GO TO 3
      IG=IDIA(I+1)-IDIA(I)-NTDD(I-1)-1
      GO TO 4
    3 IG=IDIA(2)-1
    4 IF(IG.EQ.0) GO TO 7
      DO 6 J=1,IG
    6 S=S+ABOR(IDIA(I+1)-J)*BTRA(NOBO(I)-J)
C
C     CALCULER LE RESIDU
C
    7 RES = ( S - BBOR (I) ) / COEF(NOG1(II))
      IF (NPSI.EQ.0)  GOTO  8
      RES = RES - BDC42(I)
C
C     METTRE DS BDC4 LA NOUVELLE VALEUR DE OMEGA SUR GAMMA1
C
    8 BDC45(I) = BDC45(I) - SIGMA * RES
    1 CONTINUE
      END
