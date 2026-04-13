      SUBROUTINE ED2POR(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. ED2POR
C                   -----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT BARRE PORTIQUE
C  ---   U,V,TETA ( CF SP ED2P1D OU BROCHURE 95 )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : D. LEROY  INRIA 1984
C  ...................................................................
      DIMENSION M(*),MD(41),XD(9),XDP(8)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/40,0,0,0,200027,
     +          2,2,2,0,2,3,1,1,0,1,
     +          12*0,
     +          3,1,1,2,1,3,1,1,1,1, 1,1, 1,1/
      DATA LD,XDP/8, 0.,0.,1.,0.,0.,0.,1.,0./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('SEGM')
      MD(4) = ICHAR4('2POR')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN YROTATION EN Z   ',
     +            MD(16),12)
      CALL DOMAIL(M,M,MD,XD)
      END
