      SUBROUTINE EDQ23D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT DE PLAQUE QUADQ23D
C ---   (QUADRANGLE Q2 3 INCONNUES DROIT)
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F.TUPINIER MAI 84
C ......................................................................
      DIMENSION MD(49),XD(25),XDP(24),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/48,0,0,0,200056,4,8,4,0,2,3,1,1,0,0,
     +        0,0,0,0, 0,0,0,0, 0,0,0,0,
     +        3,1,1,2,1,3,1,1,1,1,12*1/
      DATA LD,XDP/24,0.,0.,1.,0.,1.,1.,0.,1.,0.5,0.,1.,0.5,0.5,1.,0.,0.5
     +            ,0.,0.,1.,0.,1.,1.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('Q23D')
      CALL TRCHTA('ROTATION EN X   ', MD(16), 4)
      CALL TRCHTA('ROTATION EN Y   ', MD(20), 4)
      CALL TRCHTA('DEPLAC.  NORMAL.', MD(24), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
