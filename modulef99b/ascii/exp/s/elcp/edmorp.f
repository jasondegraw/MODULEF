      SUBROUTINE EDMORP(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA MORP ELAS
C  ---
C  INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : SFAYOLLE                       , INRIA 1986
C  ...................................................................
      DIMENSION M(*),MD(    36),XD(    19),XDP(    18)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     +          35,     0,     0,     0,200060,     3
     +     ,     6,     3,     0,     2,     1,     2
     +     ,     1,     0,     0,     0,     0,     0
     +     ,     0,     1,     1,     1,     1,     1
     +     ,     1,     1,     6,     1,     1,     1
     +     ,     2,     2,     2,     1,     1,     1
     +     /
      DATA LD/    18/
      DATA XDP/
     +       0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     , 0.5000000, 0.0000000, 0.5000000
     +     , 0.5000000, 0.0000000, 0.5000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     /
      CALL TRCHTA('DEPLAC. NORMAL. ' , MD(    16) , 4 )
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('MORP')
      CALL DOMAIL(M,M,MD,XD)
      END
