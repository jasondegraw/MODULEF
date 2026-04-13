      SUBROUTINE NDAQ1D(M,ICHOIX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUAD AQ1D ELNL
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P.LE TALLEC LCPC               , INRIA 1985
C  ...................................................................
      DIMENSION M(*),MD(    47),XD(    17),XDP(    16)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     +          46,     0,     0,     0,400005,     4
     +     ,     4,     4,     0,     2,     3,     1
     +     ,     1,     0,     1,     0,     0,     0
     +     ,     0,     0,     0,     0,     0,     0
     +     ,     0,     0,     0,     3,     1,     1
     +     ,     2,     1,     3,     1,     1,     1
     +     ,     1,     1,     1,     1,     1,     1
     +     ,     1,     1,     1,     1,     4/
      DATA LD/    16/
      DATA XDP/
     +       0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 1.0000000, 1.0000000
     +     , 0.0000000, 1.0000000, 0.0000000
     +     , 0.0000000, 1.0000000, 0.0000000
     +     , 1.0000000, 1.0000000, 0.0000000
     +     , 1.0000000
     +     /
      CALL TRCHTA('DEPLACEMENT EN R' , MD(    16) , 4 )
      CALL TRCHTA('DEPLACEMENT EN Z' , MD(    20) , 4 )
      CALL TRCHTA('DEPLACEMENT EN Q' , MD(    24) , 4 )
      MD(2) = ICHAR4('ELNL')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('AQ1D')
         IF (ICHOIX .EQ. 1 .OR. ICHOIX .EQ. 2) THEN
         CALL DOMAIL(M,M,MD,XD)
      ELSE
         CALL CTEINI(M,MD,XD)
      END IF
      END
