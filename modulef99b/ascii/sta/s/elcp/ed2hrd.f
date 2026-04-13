      SUBROUTINE ED2HRD(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT DE PLAQUE TRIA2HRD
C ---   (MODIFIED ASSUMED STRESSES HYBRID ELEMENT)
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : D.MARINI,LAN-CNR,PAVIA,ET IRIA, JANVIER 1980
C ......................................................................
      DIMENSION M(*),MD(31),XD(13),XDP(12)
      EQUIVALENCE (XD(1),LD), (XD(2),XDP(1))
      DATA MD/30,0,0,0,200047,3,3,3,0,
     +2,1,1,1,0,1,0,0,0,0,1,1,3,1,
     +2,3,3*1,3*1/
      DATA LD/12/,XDP/0.,0.,1.,0.,0.,1.,0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('2HRD')
      CALL TRCHTA('DEPLAC.  NORMAL.', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
