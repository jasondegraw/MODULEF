      SUBROUTINE EDQ23C(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT DE PLAQUE QUADQ23C
C ---   (QUADRANGLE Q2 3 INCONNUES COURBE)
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F.TUPINIER MAI 84
C ......................................................................
      DIMENSION MD(53),XD(33),XDP(32),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/52,0,0,0,200057,4,8,8,0,2,3,1,1,0,1,
     +        0,0,0,0, 0,0,0,0, 0,0,0,0,
     +        3,1,1,2,1,3,1,1,1,1,16*1/
      DATA LD,XDP/32,0.,0.,1.,0.,1.,1.,0.,1.,0.5,0.,1.,0.5,0.5,1.,0.,0.5
     +            ,0.,0.,1.,0.,1.,1.,0.,1.,0.5,0.,1.,0.5,0.5,1.,0.,0.5/
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('Q23C')
      CALL TRCHTA('ROTATION EN X   ', MD(16), 4)
      CALL TRCHTA('ROTATION EN Y   ', MD(20), 4)
      CALL TRCHTA('DEPLAC.  NORMAL.', MD(24), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
