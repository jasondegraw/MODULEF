      SUBROUTINE EDP2P1(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA P2P1 ELAS
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : KAISS                          , INRIA 1987
C  ...................................................................
      DIMENSION M(*),MD(    53),XD(    19),XDP(    18)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     &          52,     0,     0,     0,200026,     3
     &     ,     6,     3,     0,     2,     3,     2
     &     ,     1,     0,     0,     0,     0,     0
     &     ,     0,     0,     0,     0,     0,     0
     &     ,     0,     0,     0,     3,     2,     1
     &     ,     1,     2,     1,     3,     1,     1
     &     ,     1,     2,     1,     1,     1,     1
     &     ,     1,     1,     1,     1,     1,     2
     &     ,     2,     2,     1,     1,     1
     &     /
      DATA LD/    18/
      DATA XDP/
     &       0.0000000, 0.0000000, 1.0000000
     &     , 0.0000000, 0.0000000, 1.0000000
     &     , 0.5000000, 0.0000000, 0.5000000
     &     , 0.5000000, 0.0000000, 0.5000000
     &     , 0.0000000, 0.0000000, 1.0000000
     &     , 0.0000000, 0.0000000, 1.0000000
     &     /
      CALL TRCHTA('VITESSE EN X    ' , MD(    16) , 4 )
      CALL TRCHTA('VITESSE EN Y    ' , MD(    20) , 4 )
      CALL TRCHTA('PRESSION        ' , MD(    24) , 4 )
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('P2P1')
      CALL DOMAIL(M,M,MD,XD)
      END
