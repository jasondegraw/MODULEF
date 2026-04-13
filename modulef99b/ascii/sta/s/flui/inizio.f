      SUBROUTINE INIZIO(COORD,U0,UL,GL,UU,GU,NOE,IFRO,EPS)
C  **************************************************************
C              SUBROUTINE INIZIO
C
C  BUT: INITIALISATION DE SOUS-SOLUTIONS ET SUPER-SOLUTION PAR
C  ---  PRISE EN COMPTE DES CONDITIONS LIMITES.(MODULE DAMIAN)
C  **************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  **************************************************************
      DIMENSION COORD(*),U0(*),UL(*),GL(*),UU(*),GU(*),IFRO(*)
      AA = 0.
      DO 1 I = 1,NOE
      X1 = COORD(2*I-1)
      Y1 = COORD(2*I)
      U0(I) = 0.
      K = IFRO(I)
      IF(K.EQ.1.OR.K.EQ.2) U0(I) = UZERO(X1,Y1,K)
      IF(U0(I).GE.AA) AA = U0(I)
      UL(I) = 0.
    1 GL(I) = 0.
      AMAX = COORD(2)+U0(1)
      DO 2 I = 2,NOE
      C = COORD(2*I)+U0(I)
    2 IF(AMAX.LE.C) AMAX = C
      DO 3 I = 1,NOE
      UU(I) = AMAX-COORD(2*I)
    3 GU(I) = 1.
      EPS = EPS*AA
      END
