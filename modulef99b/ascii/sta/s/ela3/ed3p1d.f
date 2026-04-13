      SUBROUTINE ED3P1D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. ED3P1D
C                      -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TETR3P1D ELASTIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR T.CAMPOS LAN189 PARIS SEPTEMBRE 1979
C ......................................................................
C
      DIMENSION M(*),MD(45),XD(25),XDP(24)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/44,0,0,0,200011,
     +        5,4,4,0,3,3,1,1,0,1,
     +        0,0,0,0,0,0,0,0,0,0,0,0,
     +        3,1,1,2,1,3,1,1,1,1,
     +        4*1,4*1/
      DATA LD,XDP/24,
     + 0., 0., 0.,  1., 0., 0.,  0., 1., 0.,  0., 0., 1.,
     + 0., 0., 0.,  1., 0., 0.,  0., 1., 0.,  0., 0., 1./
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TETR')
      MD(4) = ICHAR4('3P1D')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN YDEPLACEMENT EN Z',
     +   MD(16), 12)
      CALL DOMAIL(M,M,MD,XD)
      END
