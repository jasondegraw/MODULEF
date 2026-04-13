         SUBROUTINE TD2P2C(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP  TD2P2C
C                  ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA2P2C THERMIQUE
C ----
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : D. LEROY INRIA
C ......................................................................
      DIMENSION MD(35),XDP(24),XD(25),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/34,0,0,0,100003,3,6,6,0,2,1,1,1,0,1,0
     +,0,0,0,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/24,0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,0.,0.5,0.,0.,
     +1.,0.,0.,1.,0.5,0.,0.5,0.5,0.,0.5/
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('2P2C')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
