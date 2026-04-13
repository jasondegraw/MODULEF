       SUBROUTINE EDAP2C(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIAAP2C ELASTIQUE
C ---   AXISYMETRIUQUE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : INRIA  F. BAY
C ......................................................................
      DIMENSION M(*),MD(42),XD(25),XDP(24)
      EQUIVALENCE (XD(1),LD) , (XD(2),XDP(1))
      DATA MD/41,0,0,0,200045,3,
     +           6,6,0,2,2,1,1,0,1,
     +           0,0,0,0,
     +           0,0,0,0,
     +           2,1,1,2,1,1,1,
     +           6*1,6*1/
      DATA LD/24/,XDP/
     +     0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,0.,0.5,
     +     0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,0.,0.5/
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('AP2C')
      CALL TRCHTA('DEPLACEMENT RADIDEPLACEMENT AXIA', MD(16), 8)
      CALL DOMAIL(M,M,MD,XD)
      END
