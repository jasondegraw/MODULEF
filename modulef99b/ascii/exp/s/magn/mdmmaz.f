      SUBROUTINE MDMMAZ(M)
C **********************************************************************
C                 S.P. MDMMAZ
C                 -----------
C **********************************************************************
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIAMMAZ
C ---
C **********************************************************************
C PROGRAMMEUR: LE MEUR LAL JANVIER 1994
C **********************************************************************
      DIMENSION M(*),MD(36),XDP(18),XD(19)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/35,0,0,0,500004,3,6,3,0,2,1,2,1,0,0,
     +        0,0,0,0, 1,1, 1,1, 1,1, 1,18,
     +        3*1, 3*2, 3*1 / 
C
      DATA LD/18/,XDP/ 0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,0.,0.5,
     +                0.0,0.0,1.0,0.0,0.0,1.0/
C
      MD(2)= ICHAR4('MAXW')
      MD(3)= ICHAR4('TRIA')
      MD(4)= ICHAR4('MMAZ')
      CALL TRCHTA('CHAMP ELECTRIQUE', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
