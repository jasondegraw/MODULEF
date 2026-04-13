      SUBROUTINE EDP6HI(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT DE PLAQUE TRIAARGY
C ----
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR
C ......................................................................
      DIMENSION M(*),MD(48),XD(21),XDP(20)
      EQUIVALENCE (XD(1),LD), (XD(2),XDP(1))
      DATA MD/47,0,0,0,200068,3,7,3,0,2,1,
     &3,1,0,0,0,0,0,0,1,1,1,1,6,1,3,1,1,1,
     &2,3,7,10,8,6,15,1,1,3*1,3*2,3,3*1/
      DATA LD/20/,XDP/0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,
     &0.,0.5,.3333333,.33333333,0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('P6HI')
      CALL TRCHTA('DEPLAC.  NORMAL.', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      RETURN
      END
