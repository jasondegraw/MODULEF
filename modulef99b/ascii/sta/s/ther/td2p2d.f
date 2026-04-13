      SUBROUTINE TD2P2D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP  TD2P2D
C                  ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA2P2D THERMIQUE
C ----
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA  OCTOBRE 1977
C ......................................................................
      DIMENSION MD(32),XD(19),XDP(18),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/31,0,0,0,100002,3,6,3,0,2,1,1,1,0,0,0,
     +0,0,0,1,1,1,1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/18,0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,0.,0.5,
     +0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('2P2D')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
