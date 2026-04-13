      SUBROUTINE TDAP2C(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA AP2C THER
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE                      , INRIA 1985
C  ...................................................................
      DIMENSION M(*),MD(    35),XD(    25),XDP(    24)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     +          34,     0,     0,     0,100045,     3
     +     ,     6,     6,     0,     2,     1,     1
     +     ,     1,     0,     1,     0,     0,     0
     +     ,     0,     1,     1,     1,     1,     1
     +     ,     1,     1,     1,     1,     1,     1
     +     ,     1,     1,     1,     1,     1
     +     /
      DATA LD/    24/
      DATA XDP/
     +       0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     , 0.5000000, 0.0000000, 0.5000000
     +     , 0.5000000, 0.0000000, 0.5000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     , 0.5000000, 0.0000000, 0.5000000
     +     , 0.5000000, 0.0000000, 0.5000000
     +     /
      CALL TRCHTA('TEMPERATURE     ' , MD(    16) , 4 )
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('AP2C')
      CALL DOMAIL(M,M,MD,XD)
      END
