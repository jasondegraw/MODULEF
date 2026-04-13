      SUBROUTINE NDA7NO(M,ICHOIX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA A7NO ELNL
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MARINA VIDRASCU                , INRIA 1986
C  ...................................................................
      DIMENSION M(*),MD(    49),XD(    21),XDP(    20)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA  MD/
     +          48,     0,     0,     0,400006,     3
     +     ,     7,     3,     0,     2,     3,     1
     +     ,     1,     0,     0,     0,     0,     0
     +     ,     0,     0,     0,     0,     0,     0
     +     ,     0,     0,     0,     3,     1,     1
     +     ,     2,     1,     3,     1,     1,     1
     +     ,     1,     1,     1,     1,     1,     1
     +     ,     1,     1,     1,     1,     1,     3
     +     ,     9/
      DATA LD/    20/
      DATA XDP/
     +       0.0000000, 0.0000000, 1.0000000
     +     , 0.0000000, 0.0000000, 1.0000000
     +     , 0.5000000, 0.0000000, 0.5000000
     +     , 0.5000000, 0.0000000, 0.5000000
     +     , 0.3333330, 0.3333330, 0.0000000
     +     , 0.0000000, 1.0000000, 0.0000000
     +     , 0.0000000, 1.0000000
     +     /
      CALL TRCHTA('DEPLACEMENT EN R' , MD(    16) , 4 )
      CALL TRCHTA('DEPLACEMENT EN Z' , MD(    20) , 4 )
      CALL TRCHTA('DEPLACEMENT EN Q' , MD(    24) , 4 )
      MD(2) = ICHAR4('ELNL')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('A7NO')
      IF (ICHOIX .EQ. 1 .OR. ICHOIX .EQ. 2) THEN
         CALL DOMAIL(M,M,MD,XD)
      ELSE
         CALL CTEINI(M,MD,XD)
      END IF
      END
