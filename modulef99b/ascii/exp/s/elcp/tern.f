      SUBROUTINE TERN(X,Y,BE,NDSM,SURFAF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE ELEMENTAIR POUR
C  ---     L'ELEMENT ASHE H31D
C  PARAMETRES D'ENTREE
C    X , Y  : ABSCISSE ET ORDONNEE DES 3 SOMMETS
C    NDSM   : NBRE DES SECONDS MEMBRES
C    SURFAF : VALEURS DES CHARGES AU BARYCENTRE DE L'ELEMENT
C  PARAMETRES RESULTATS
C    BE     : TABLEAU DES SECONDS MEMBRES DE L'ELEMENT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: D.MARINI,LAN-CNR, PAVIA ET IRIA, JANVIER 1980
C ....................................................................
      DOUBLE PRECISION BE,F,BF,B,AUS,A,COF,AA,A11,A12,A21
     +,A22,DET,P1,SURFAF
      DIMENSION BF(9),BE(NDSM,*),X(*),Y(*),SURFAF(*)
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A21,A22,DET,
     +AUS(21),B(9,9),A(45),F(9),N(698)
      CALL EFVI(A11,A12,A21,A22,F)
      CALL BTA(B,A)
      DO 2 IC=1,9
      AA=0.
      DO 1 IR=1,9
    1 AA=AA+B(IR,IC)*F(IR)
    2 BE(1,IC)=2.*AA
C
      CALL BIFFI(BF)
      DO 3 IC=1,9
    3 BE(1,IC)=BE(1,IC)-BF(IC)
      IF(NDSM.EQ.1) GO TO 7
      DO 5 K=2,NDSM
      P1=SURFAF(K)
      DO 4 I=1,9
    4 BE(K,I)=BE(1,I)*P1
    5 CONTINUE
    7 I=1
      P1=SURFAF(I)
      DO 6 I=1,9
    6 BE(1,I)=BE(1,I)*P1
      END
