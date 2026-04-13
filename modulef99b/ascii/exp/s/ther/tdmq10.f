      SUBROUTINE TDMQ10(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. TDMQ10
C                      -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUADMQ10 THERMIQUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: DUPUY J M LAN189 JANVIER 1980
C ......................................................................
      DIMENSION M(*),MD(31),XDP(16),XD(17)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/30,0,0,0,100035,
     +4,4,4,0,2,1,1,1,0,0,
     +0,0,0,0,
     +1,1,1,18,1,1,1,1,1,1,1,1/
      DATA LD,XDP/16,
     +0.5,0.,1.,0.5,0.5,1.,0.,0.5,
     +0.,0.,1.,0.,1.,1.,0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('MQ10')
      CALL TRCHTA('GRADIENT', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
