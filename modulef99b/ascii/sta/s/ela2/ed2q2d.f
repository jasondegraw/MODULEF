      SUBROUTINE ED2Q2D(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUAD 2Q2D THER
C ---  
C INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : B.CARDOT                       , INRIA 1985
C  ...................................................................
      DIMENSION M(*),MD(    43),XD(    27),XDP(    26)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     +          42,     0,     0,     0,200007,     4
     +     ,     9,     4,     0,     2,     2,     1
     +     ,     1,     0,     0,     0,     0,     0
     +     ,     0,     0,     0,     0,     0,     2
     +     ,     1,     1,     2,     1,     1,     1
     +     ,     1,     1,     1,     1,     1,     1
     +     ,     1,     1,     1,     1,     1,     1
     +     ,     1
     +     /
      DATA LD/    26/
      DATA XDP/
     +       0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 1.0000000, 1.0000000
     +     , 0.0000000, 1.0000000, 0.5000000
     +     , 0.0000000, 1.0000000, 0.5000000
     +     , 0.5000000, 1.0000000, 0.0000000
     +     , 0.5000000, 0.5000000, 0.5000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 1.0000000, 1.0000000
     +     , 0.0000000, 1.0000000
     +     /
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y', MD(16) , 8 )
C      CALL TRCHTA('TEMPERATURE     ' , MD(    16) , 8 )
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('2Q2D')
      CALL DOMAIL(M,M,MD,XD)
      END
