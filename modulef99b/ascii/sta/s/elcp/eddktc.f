            SUBROUTINE EDDKTC(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT DE COQUE 
C ---   'TRIA DKTC'
C       INITIALISATION DES TABLEAUX MD ET XDP : CF.BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PILAR MATO (SANTIAGO DE COMPOSTELA) * INRIA, AOUT 1986 *
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION M(*),MD(67),XD(19),XDP(18)
      EQUIVALENCE (XD(1),LD), (XD(2),XDP(1))
      DATA MD/
     &           66,  0,  0,  0,  200074,  3,
     &            6,  3,  0,  2,       5,  2,
     &            1,  0,  0,  0,       0,  0,
     &            0,  0,  0,  0,       0,  0,
     &            0,  0,  0,  0,       0,  0,
     &            0,  0,  0,  0,       0,  5,
     &            2,  1,  1,  2,       1,  3,
     &            1,  4,  1,  5,       1,  1,
     &            1,  2,  1,  1,       1,  1,
     &            1,  1,  1,  1,       1,  1,
     &            1,  2,  2,  2,       1,  1,
     &            1  /
      DATA LD/18/
      DATA XDP/
     &           0.0,  0.0,  1.0,
     &           0.0,  0.0,  1.0,
     &           0.5,  0.0,  0.5,
     &           0.5,  0.0,  0.5,
     &           0.0,  0.0,  1.0,
     &           0.0,  0.0,  1.0  /
C
      CALL TRCHTA('DEPLACEMENT A1   ',MD(16),4)
      CALL TRCHTA('DEPLACEMENT A2   ',MD(20),4)
      CALL TRCHTA('DEPLACEMENT A3   ',MD(24),4)
      CALL TRCHTA('ROTATION 1       ',MD(28),4)
      CALL TRCHTA('ROTATION 2       ',MD(32),4)
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('DKTC')
      CALL DOMAIL(M,M,MD,XD)
      END
