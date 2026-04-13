      SUBROUTINE ED3POR(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT SEGM 3POR ELAS
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : C. COMPE  INRIA  AOUT 1986
C  ...................................................................
      DIMENSION M(*),MD(    62),XD(    13),XDP(    12)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     +          61,     0,     0,     0,200062,     2
     +     ,     2,     2,     0,     3,     6,     1
     +     ,     1,     0,     1,     0,     0,     0
     +     ,     0,     0,     0,     0,     0,     0
     +     ,     0,     0,     0,     0,     0,     0
     +     ,     0,     0,     0,     0,     0,     0
     +     ,     0,     0,     0,     6,     1,     1
     +     ,     2,     1,     3,     1,     4,     1
     +     ,     5,     1,     6,     1,     1,     1
     +     ,     1,     1,     1,     1,     1,     1
     +     ,     1,     1
     +     /
      DATA LD/    12/
      DATA XDP/
     +       0.0000000, 0.0000000, 0.0000000
     +     , 1.0000000, 0.0000000, 0.0000000
     +     , 0.0000000, 0.0000000, 0.0000000
     +     , 1.0000000, 0.0000000, 0.0000000
     +     /
      CALL TRCHTA('DEPLACEMENT EN X' , MD(    16) , 4 )
      CALL TRCHTA('DEPLACEMENT EN Y' , MD(    20) , 4 )
      CALL TRCHTA('DEPLACEMENT EN Z' , MD(    24) , 4 )
      CALL TRCHTA('ROTATION SUR X  ' , MD(    28) , 4 )
      CALL TRCHTA('ROTATION SUR Y  ' , MD(    32) , 4 )
      CALL TRCHTA('ROTATION SUR Z  ' , MD(    36) , 4 )
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('SEGM')
      MD(4) = ICHAR4('3POR')
      CALL DOMAIL(M,M,MD,XD)
      END
