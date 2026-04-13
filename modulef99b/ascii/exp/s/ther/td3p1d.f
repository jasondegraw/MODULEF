      SUBROUTINE TD3P1D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. TD3P1D
C                    -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TETR3P1D THERMIQUE
C -----
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR T.CAMPOS LAN189 PARIS SEPTEMBRE 1979
C ......................................................................
      DIMENSION M(*),MD(31),XD(25),XDP(24)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/30,0,0,0,100011,
     +         5,4,4,0,3,1,1,1,0,1,
     +         0,0,0,0,
     +         1,1,1,1,4*1,4*1/
      DATA LD,XDP/24,
     + 0., 0., 0.,  1., 0., 0.,  0., 1., 0.,  0., 0., 1.,
     + 0., 0., 0.,  1., 0., 0.,  0., 1., 0.,  0., 0., 1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TETR')
      MD(4) = ICHAR4('3P1D')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
