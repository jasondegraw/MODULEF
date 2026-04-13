      SUBROUTINE CLASND (LISNOD,COOR,COOL)
C
C***********************************************************************
C     BUT : RECUPERATION DES COORDONNEES DES NOEUDS D'UNE LISTE DONNEE
C           ET RANGEMENT GLOBAL PAR SOMMES DE COORDONNEES CROISSANTES
C           OU PAR ABSCISSES CROISSANTES POUR LES ZONES SYMETRIQUES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER          LISNOD(NBND)
      DOUBLE PRECISION COOR(2,NOE),COOL(2,NBND),S,SJ,SL,SMIN,X,XI,Y,YI
      COMMON /CTFPAR/  CTFPA1,NOE,CTFPA2(13)
      COMMON /CTFINT/  IBID1,CTFIN1(2),NBND,CTFIN2(7)
C
C - - RELEVE DES COORDONNEES DES NOEUDS SPECIFIES PAR LISNOD
C
      DO 1 J=1,NBND
      NOD = LISNOD(J)
      DO 1 I=1,2
    1 COOL(I,J)= COOR(I,NOD)
C
C - - RANGEMENT DES NOEUDS PAR SOMMES DE COORDONNEES CROISSANTES :
C - - CHANGEMENT D'AXES S'IL Y A DES COORDONNEES NEGATIVES
C
      X = 0.D0
      Y = 0.D0
      DO 2 I=1,NBND
      XI = COOL(1,I)
      IF (XI.LT.0.D0 .AND. XI.LT.X)  X = XI
      YI = COOL(2,I)
      IF (YI.LT.0.D0 .AND. YI.LT.Y)  Y = YI
    2 CONTINUE
      IF (X.LT.0.D0)  THEN
         DO 3 I=1,NBND
    3    COOL(1,I) = COOL(1,I)-X
      END IF
      IF (Y.LT.0.D0)  THEN
         DO 4 I=1,NBND
    4    COOL(2,I) = COOL(2,I)-Y
      END IF
C
C - - DETECTION DE LA PLUS PETITE SOMME DE COORDONNEES
C - - S'IL Y EN A DEUX, LA ZONE EST SYMETRIQUE
C
      SMIN  = 1.D15
      NBMIN = 1
      DO 5 I=1,NBND
      S = COOL(1,I)+COOL(2,I)
      IF (DABS (S-SMIN) .LT. 1.D-10)  NBMIN = NBMIN+1
      IF (S.LT.SMIN)  SMIN = S
    5 CONTINUE
C
C - - RANGEMENT PAR SOMMES DE COORDONNEES CROISSANTES
C
      IF (NBMIN.EQ.1)  THEN
         DO 7 I=1,NBND-1
         DO 7 J=1,NBND-I
         L  = J+1
         SJ = COOL(1,J)+COOL(2,J)
         SL = COOL(1,L)+COOL(2,L)
         IF (SJ.GT.SL)  THEN
            ND        = LISNOD(J)
            LISNOD(J) = LISNOD(L)
            LISNOD(L) = ND
            DO 6 K=1,2
            X         = COOL(K,J)
            COOL(K,J) = COOL(K,L)
    6       COOL(K,L) = X
         END IF
    7    CONTINUE
C
C - - POUR UNE ZONE SYMETRIQUE, RANGEMENT PAR RAPPORT A X OU Y
C
      ELSE
         IDL = 1
         DO 8 I=1,NBND-1
         IF (DABS (COOL(1,I)-COOL(1,I+1)).LT.1.D-10)  THEN
            IDL = 2
            GO TO 9
         END IF
    8    CONTINUE
    9    DO 11 I=1,NBND-1
         DO 11 J=1,NBND-I
         L = J+1
         IF (COOL(IDL,J).GT.COOL(IDL,L))  THEN
            ND        = LISNOD(J)
            LISNOD(J) = LISNOD(L)
            LISNOD(L) = ND
            DO 10 K=1,2
            X         = COOL(K,J)
            COOL(K,J) = COOL(K,L)
   10       COOL(K,L) = X
         END IF
   11    CONTINUE
      END IF
C
      END
