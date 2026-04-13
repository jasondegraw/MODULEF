      SUBROUTINE ED2RAC(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT SEGM 2RAC ELAS
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : S. FAYOLLE    -     INRIA 1985
C  ...................................................................
      DIMENSION M(*),MD(    60),XD(    13),XDP(    12)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     +          59,     0,     0,     0,200061,     9
     +     ,     3,     3,     0,     2,     4,     2
     +     ,     1,     0,     1,     0,     0,     0
     +     ,     0,     0,     0,     0,     0,     0
     +     ,     0,     0,     0,     0,     0,     0
     +     ,     0,     3,     4,     1,     1,     2
     +     ,     1,     3,     1,     1,     1,     2
     +     ,     1,     3,     1,     4,     1,     1
     +     ,     1,     1,     1,     1,     1,     1
     +     ,     1,     2,     1,     1,     1,     1
     +     /
      DATA LD/    12/
      DATA XDP/
     +      -1.0000000, 0.0000000, 0.0000000
     +     , 0.0000000, 1.0000000, 0.0000000
     +     ,-1.0000000, 0.0000000, 0.0000000
     +     , 0.0000000, 1.0000000, 0.0000000
     +     /
      CALL TRCHTA('DEPLACEMENT EN X' , MD(    16) , 4 )
      CALL TRCHTA('DEPLACEMENT EN Y' , MD(    20) , 4 )
      CALL TRCHTA('ROTATION EN Z   ' , MD(    24) , 4 )
      CALL TRCHTA('ROTATION EN Z2  ' , MD(    28) , 4 )
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('SEGM')
      MD(4) = ICHAR4('2RAC')
      CALL DOMAIL(M,M,MD,XD)
      END
