      SUBROUTINE  TD2DCD (M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                         S.P. TD2DCD
C                         -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA2P1D THERMIQUE
C ---  (CALCUL DU TRANSPORT DE CHALEUR AVEC UN ELEMENT DECENTRE)
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P.GENDRE          CISI-SACLAY         JANVIER 1981
C ......................................................................
      DIMENSION M(*),MD(28),XD(13),XDP(12)
      EQUIVALENCE (XD(1),LD) , (XD(2),XDP(1))
      DATA MD/27,0,0,0,100042,3,
     +       3,3,0,2,1,1,1,0,1,
     +       0,0,0,0,
     +       1,1,1,
     +       3*1,3*1/
      DATA LD/12/, XDP/0.,0., 1.,0., 0.,1.,
     +                 0.,0., 1.,0., 0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('2DCD')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL (M,M,MD,XD)
      END
