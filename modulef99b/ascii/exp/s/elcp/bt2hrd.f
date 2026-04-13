      SUBROUTINE BT2HRD(B,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU PRODUIT TRANSPOSE(B)*A
C
C  PARAMETRES D'ENTREE
C  B   : TABLEAU DOUBLE PRECISION (B(9,9))
C  A   : TABLEAU DOUBLE PRECISION. SEULE LA PARTI
C        TRIANGULAIRE SUPERIEURE EST STOCKEE
C  PARAMETRES RESULTATS
C  B   :TABLEAU RESULTATS=TRANSPOSE(B)*A
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: D.MARINI, IAN-CNR, PAVIA          OCTOBRE 1982
C ....................................................................
      DOUBLE PRECISION B,A,AUS,AA
      DIMENSION B(9,*),AUS(9),A(*)
      DO 6 IC=1,9
      DO 4 J=1,9
      AA=0.
      K=J*(J-1)/2
      DO 1 I=1,J
    1 AA=AA+B(I,IC)*A(K+I)
      I1=J+1
      IF(I1-9)2,2,4
    2 DO 3 I=I1,9
      K0=I*(I-1)/2
    3 AA=AA+B(I,IC)*A(K0+J)
    4 AUS(J)=AA
      DO 5 J=1,9
    5 B(J,IC)=AUS(J)
    6 CONTINUE
      END
