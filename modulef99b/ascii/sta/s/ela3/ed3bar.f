      SUBROUTINE ED3BAR (M)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT SEGM 3BAR ELAS
C ---
C  INITIALISATION DES TABLEAUX MD ET XDP : CF DOCUMENTATION 95
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : C COMPE
C  ....................................................................
      DIMENSION M(*),MD(41),XD(13),XDP(12)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD /40 ,  0,  0,  0,  200029,  2,
     +          2 ,  2,  0,  3,  3,       1,
     +          1 ,  0,  1,  0,  0,       0,
     +          0 ,  0,  0,  0,  0,       0,
     +          0 ,  0,  0,  3,  1,       1,
     +          2 ,  1,  3,  1,  1,       1,
     +          1 ,  1,  1,  1,  1 /
      DATA LD / 12/
      DATA XDP / 0.000 , 0.000 ,0.000,
     +           1.000 , 0.000 ,0.000,
     +           0.000 , 0.000 ,0.000,
     +           1.000 , 0.000 ,0.000/
      CALL TRCHTA('DEPLACEMENT EN X',MD(16),4)
      CALL TRCHTA('DEPLACEMENT EN Y',MD(20),4)
      CALL TRCHTA('DEPLACEMENT EN Z',MD(24),4)
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('SEGM')
      MD(4) = ICHAR4('3BAR')
      CALL DOMAIL(M,M,MD,XD)
      END
