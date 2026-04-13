      SUBROUTINE FSAP1O (B,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       FSAP1O
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     LE SP FSAP1O CALCULE LES SECONDS MEMBRES ELEMENTAIRES DU PROBLEME
C     III EN OMEGA.
C
C     PARAMETRES:
C     -----------
C        B:  TABLEAU UNIDIMENSIONNEL DE TAILLE 3 MOTS CONTENANT A
C            L'ENTREE LA VALEUR DE C EN CHACUN DES TROIS NOEUDS DE
C            L'ELEMENT CONSIDERE.
C
C        BE: TABLEAU BIDIMENSIONNEL DE 1 LIGNE ET 3 COLONNES CONTENANT
C            A LA SORTIE LE SECOND MEMBRE ELEMENTAIRE CALCULE.
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     Y. DEPEURSINGE , EPFL , AVRIL 80 .
C     MODIFICATIONS : PH. CAUSSIGNAC , EPFL , AOUT 81 .
C ......................................................................
      DIMENSION B(*),BE(1,*),AUX(3,3),AU(3)
      COMMON /COEL00/ R21,Z21,R31,Z31,R32,Z32,S1M,S2M,S3M,
     +                DELTA,S1M3,S2M3,S3M3,SGN
      COMMON /XALER/ IV,BIDON(12)
      IF (IV.EQ.0)  GO  TO  4
C
C
      SGN3=SGN/3.
      AUX(1,1)=S1M3+S3M3
      AUX(1,2)=S1M3
      AUX(2,1)=AUX(1,2)
      AUX(1,3)=S3M3
      AUX(3,1)=AUX(1,3)
      AUX(2,2)=S1M3+S2M3
      AUX(2,3)=S2M3
      AUX(3,2)=AUX(2,3)
      AUX(3,3)=S2M3+S3M3
C
      DO 1 I=1,3
      AU(I)=0.
      DO 2 J=1,3
    2 AU(I)=AU(I)+AUX(I,J)*B(J)
    1 AU(I)=AU(I)*SGN3
C
      AUX(1,1)=-B(1)*R32
      AUX(1,2)=-B(2)*R32
      AUX(1,3)=-B(3)*R32
      AUX(2,1)=B(1)*R31
      AUX(2,2)=B(2)*R31
      AUX(2,3)=B(3)*R31
      AUX(3,1)=-B(1)*R21
      AUX(3,2)=-B(2)*R21
      AUX(3,3)=-B(3)*R21
C
    4 DO 3 I=1,3
    3 BE(1,I)=0.
      IF (IV.EQ.0)  RETURN
      DO 5 I=1,3
      DO 5 J=1,3
    5 BE(1,I)=BE(1,I)-AUX(I,J)*AU(J)
C
C     FIN DE FSAP1O.
      END
