      SUBROUTINE EDACQH(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT SEGM ACQH ELAS
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : BENMARIEM                      , LAL 1986
C  ...................................................................
      DIMENSION M(*),MD(41),XD(9),XDP(8)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     +          40,     0,     0,     0,200063,     2
     +     ,     2,     2,     0,     2,     3,     1
     +     ,     1,     0,     1,     0,     0,     0
     +     ,     0,     0,     0,     0,     0,     0
     +     ,     0,     0,     0,     3,     1,     1
     +     ,     2,     1,     3,     1,     1,     1
     +     ,     1,     1,     1,     1,     1
     +     /
      DATA LD/     8/
      DATA XDP/
     +       0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 0.0000000, 0.0000000
     +     , 1.0000000, 0.0000000
     +     /
      CALL TRCHTA('DEPLACEMENT EN R' , MD(16) , 4 )
      CALL TRCHTA('DEPLACEMENT EN Z' , MD(20) , 4 )
      CALL TRCHTA('ROTATION        ' , MD(24) , 4 )
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('SEGM')
      MD(4) = ICHAR4('ACQH')
      CALL DOMAIL(M,M,MD,XD)
      END
