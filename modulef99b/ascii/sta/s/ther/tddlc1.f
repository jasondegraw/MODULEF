      SUBROUTINE TDDLC1(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA DLC1 THER
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : THIERRY DUMONT / LAN LYON 1 / JANVIER 1991 /
C  ...................................................................
      DIMENSION M(*),MD(    29),XD(    13),XDP(    12)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     &          28,     0,     0,     0,100049,     3
     &     ,     3,     3,     0,     2,     1,     1
     &     ,     1,     0,     1,     0,     0,     0
     &     ,     0,     1,     1,     1,     1,     1
     &     ,     1,     1,     1,     1,     1
     &     /
      DATA LD/    12/
      DATA XDP/
     &       0.0000000, 0.0000000, 1.0000000
     &     , 0.0000000, 0.0000000, 1.0000000
     &     , 0.0000000, 0.0000000, 1.0000000
     &     , 0.0000000, 0.0000000, 1.0000000
     &     /
      CALL TRCHTA('TEMPERATURE     ' , MD(    16) , 4 )
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('DLC1')
      CALL DOMAIL(M,M,MD,XD)
      END
