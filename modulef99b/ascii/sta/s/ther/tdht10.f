         SUBROUTINE TDHT10(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. TDHT10
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIAHT10 THERMIQUE
C ---   ( HYBRIDE )
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : HERMELINE LAN 189 PARIS
C ......................................................................
      DIMENSION MD(29),XD(13),XDP(12),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/28,0,0,0,100026,3,3,3,0,2,1,1,1,0,0,
     +0,0,0,0,
     +1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/12,0.5,0.,0.5,0.5,0.,0.5,
     +0.,0., 1.,0., 0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('HT10')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
