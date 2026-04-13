      SUBROUTINE ED3R1D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. ED3R1D
C                    -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT PENT3R1D ELASTIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR T.CAMPOS LAN189 PARIS SEPTEMBRE 1979
C ......................................................................
C
      DIMENSION M(*),MD(49),XD(37),XDP(36)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/48,0,0,0,200021,
     +         6,6,6,0,3,3,1,1,0,1,
     +         0,0,0,0,0,0,0,0,0,0,0,0,
     +         3,1,1,2,1,3,1,1,1,1,
     +         6*1,6*1/
      DATA LD,XDP/36,
     +   0., 0., 0.,  1., 0., 0.,  0., 1., 0.,
     +   0., 0., 1.,  1., 0., 1.,  0., 1., 1.,
     +   0., 0., 0.,  1., 0., 0.,  0., 1., 0.,
     +   0., 0., 1.,  1., 0., 1.,  0., 1., 1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('PENT')
      MD(4) = ICHAR4('3R1D')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN YDEPLACEMENT EN Z',
     +   MD(16), 12)
      CALL DOMAIL(M,M,MD,XD)
      END
