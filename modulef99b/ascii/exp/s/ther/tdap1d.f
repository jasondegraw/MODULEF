      SUBROUTINE TDAP1D(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA AP1D THER
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE                      , INRIA 1985
C  ...................................................................
      DIMENSION M(*),MD(    29),XD(    13),XDP(    12)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     +          28,     0,     0,     0,100039,     3
     +     ,     3,     3,     0,     2,     1,     1
     +     ,     1,     0,     1,     0,     0,     0
     +     ,     0,     1,     1,     1,     1,     1
     +     ,     1,     1,     1,     1,     1
     +     /
      DATA LD/    12/
      DATA XDP/
     +       0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     /
      CALL TRCHTA('TEMPERATURE     ' , MD(    16) , 4 )
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('AP1D')
      CALL DOMAIL(M,M,MD,XD)
      END
