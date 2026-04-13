      SUBROUTINE TDMQ21(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C            S.P. TDMQ21
C            -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUADMQ21 THERMIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: DUPUY J M LAN189 PARIS MARS 1980
C ......................................................................
      DIMENSION M(*),MD(35),XDP(24),XD(25)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/34,0,0,0,100037,
     +4,8,4,0,2,1,1,1,0,0,
     +0,0,0,0,
     +1,1,1,18,12*1/
      DATA LD,XDP/24,
     +0.2113249,0.,0.7886751,0.,1.,0.2113249,
     +1.,0.7886751,0.7886751,1.,0.2113249,1.,
     +0.,0.7886751,0.,0.2113249,
     +0.,0.,1.,0.,1.,1.,0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('MQ21')
      CALL TRCHTA('GRADIENT', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
