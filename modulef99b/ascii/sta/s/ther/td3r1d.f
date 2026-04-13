      SUBROUTINE TD3R1D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. TD3R1D
C                     -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT PENT3R1D THERMIQUE
C -----
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR T.CAMPOS LAN189 PARIS SEPTEMBRE 1979
C ......................................................................
      DIMENSION M(*),MD(35),XD(37),XDP(36)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/34,0,0,0,100021,
     +         6,6,6,0,3,1,1,1,0,1,
     +         0,0,0,0,
     +         1,1,1,1,6*1,6*1/
      DATA LD,XDP/36,
     + 0., 0., 0.,  1., 0., 0.,  0., 1., 0.,
     + 0., 0., 1.,  1., 0., 1.,  0., 1., 1.,
     + 0., 0., 0.,  1., 0., 0.,  0., 1., 0.,
     + 0., 0., 1.,  1., 0., 1.,  0., 1., 1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('PENT')
      MD(4) = ICHAR4('3R1D')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
