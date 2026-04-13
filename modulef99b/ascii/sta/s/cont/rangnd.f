      SUBROUTINE RANGND (NBND,LISNOD,COOL)
C
C***********************************************************************
C     BUT : RANGEMENT DES COORDONNEES DES NOEUDS D'UNE LISTE DONNEE,
C           PAR SOMMES DE COORDONNEES CROISSANTES OU PAR ABSCISSES
C           CROISSANTES POUR LES ZONES SYMETRIQUES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AVRIL 1990                   :
C-----------------------------------------------------------------------
C
      INTEGER          LISNOD(*)
      DOUBLE PRECISION COOL(2,*),S,SJ,SL,SMIN,X,XI,Y,YI
C
C - - RANGEMENT DES NOEUDS PAR SOMMES DE COORDONNEES CROISSANTES :
C - - CHANGEMENT D'AXES S'IL Y A DES COORDONNEES NEGATIVES
C
      X = 0.D0
      Y = 0.D0
      DO 1 I=1,NBND
      XI = COOL(1,I)
      IF (XI.LT.0.D0 .AND. XI.LT.X)  X = XI
      YI = COOL(2,I)
      IF (YI.LT.0.D0 .AND. YI.LT.Y)  Y = YI
    1 CONTINUE
      IF (X.LT.0.D0)  THEN
         DO 2 I=1,NBND
    2    COOL(1,I) = COOL(1,I)-X
      END IF
      IF (Y.LT.0.D0)  THEN
         DO 3 I=1,NBND
    3    COOL(2,I) = COOL(2,I)-Y
      END IF
C
C - - DETECTION DE LA PLUS PETITE SOMME DE COORDONNEES
C - - S'IL Y EN A DEUX, LA ZONE EST SYMETRIQUE
C
      SMIN  = 1.D15
      NBMIN = 1
      DO 4 I=1,NBND
      S = COOL(1,I)+COOL(2,I)
      IF (DABS (S-SMIN) .LT. 1.D-10)  NBMIN = NBMIN+1
      IF (S.LT.SMIN)  SMIN = S
    4 CONTINUE
C
C - - RANGEMENT PAR SOMMES DE COORDONNEES CROISSANTES
C
      IF (NBMIN.EQ.1)  THEN
         DO 6 I=1,NBND-1
         DO 6 J=1,NBND-I
         L  = J+1
         SJ = COOL(1,J)+COOL(2,J)
         SL = COOL(1,L)+COOL(2,L)
         IF (SJ.GT.SL)  THEN
            ND        = LISNOD(J)
            LISNOD(J) = LISNOD(L)
            LISNOD(L) = ND
            DO 5 K=1,2
            X         = COOL(K,J)
            COOL(K,J) = COOL(K,L)
    5       COOL(K,L) = X
         END IF
    6    CONTINUE
C
C - - POUR UNE ZONE SYMETRIQUE, RANGEMENT PAR RAPPORT A X OU Y
C
      ELSE
         IDL = 1
         DO 7 I=1,NBND-1
         IF (DABS (COOL(1,I)-COOL(1,I+1)).LT.1.D-10)  THEN
            IDL = 2
            GO TO 8
         END IF
    7    CONTINUE
    8    DO 10 I=1,NBND-1
         DO 10 J=1,NBND-I
         L = J+1
         IF (COOL(IDL,J).GT.COOL(IDL,L))  THEN
            ND        = LISNOD(J)
            LISNOD(J) = LISNOD(L)
            LISNOD(L) = ND
            DO 9 K=1,2
            X         = COOL(K,J)
            COOL(K,J) = COOL(K,L)
    9       COOL(K,L) = X
         END IF
   10    CONTINUE
      END IF
C
      END
