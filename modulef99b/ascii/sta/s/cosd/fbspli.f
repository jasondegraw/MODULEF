      SUBROUTINE FBSPLI(K,N,L,KD,X,T,FBS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: CALCUL DES VALEURS DE TOUTES LES FONCTIONS B-SPLINES D'ORDRE L
C ---  (DEPENDANTES DES PARAMETRES K, N ET T(1:N+K)) ET DE SES
C      DERIVEES JUSQU'A L'ORDRE KD, AU POINT X.
C
C PARAMETRES D'ENTREE:
C -------------------
C  K  = ORDRE DES FONCTIONS DE BASE B-SPLINES
C  N  = NOMBRE DE COORDONNEES DES POINTS D'INTERPOLATION
C  L  = ORDRE DES FONCTIONS B-SPLINES A CALCULER
C  KD = ORDRE DE DERIVATION
C  X  = POINT OU ON CALCULE LES FONCTIONS
C  T  = SUITE DE COORDONNEES T(1:N+K) DES POINTS DE RACCORD DES
C       FONCTIONS B-SPLINES
C
C PARAMETRES DE SORTIE:
C --------------------
C  FBS = TABLEAU FBS(1:N,1:KD+1) CONTENANT LES VALEURS DES FONCTIONS
C        B-SPLINES ET DE SES DERIVEES AU POINT X
C                    J-1
C                   D    B(I,L)
C        FBS(I,J) = ----------- (X)  I=1,...,N  J=1,...,KD+1
C                         J-1
C                      D X
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: F. PALMA, INRIA ET UNIV. MALAGA, MAI-87.
C ....................................................................
      DOUBLE PRECISION X,FBS(N,KD+1),C1,C2
      DIMENSION T(N+K)
C
 1000 FORMAT(' %% ERREUR FBSSPL: ',A)
C INITIALISATION
      IMPRIM = IINFO('I')
C VERIFICATION DES DONNEES
      IF (K.LT.1) THEN
       WRITE(IMPRIM,1000) 'K<1'
       CALL ARRET(9878)
      ELSEIF (N.LT.K) THEN
       WRITE(IMPRIM,1000) 'N<K'
       CALL ARRET(9878)
      ELSEIF (L.LT.1.OR.L.GT.K) THEN
       WRITE(IMPRIM,1000) 'L<1 OU L>K'
       CALL ARRET(9878)
      ELSEIF (KD.LT.0) THEN
       WRITE(IMPRIM,1000) 'KD<0'
       CALL ARRET(9878)
      ELSEIF (X.LT.DBLE(T(1)).OR.X.GT.DBLE(T(N+K))) THEN
       WRITE(IMPRIM,1000) 'X N''APPARTIENT PAS A [T(1),T(N+K)]'
       CALL ARRET(9878)
      ELSE
       DO 1 I=1,K
        IF (T(I).NE.T(1).OR.T(N+I).NE.T(N+1)) THEN
         WRITE(IMPRIM,1000) 'ERREUR DANS LA SUITE T(1:N+K)'
         CALL ARRET(9878)
        ENDIF
    1  CONTINUE
       DO 2 I=K,N
        IF (T(I).GT.T(I+1)) THEN
         WRITE(IMPRIM,1000) 'ERREUR DANS LA SUITE T(1:N+K)'
         CALL ARRET(9878)
        ENDIF
    2  CONTINUE
       DO 3 I=1,N
        IF (T(I).GE.T(I+K)) THEN
         WRITE(IMPRIM,1000) 'ERREUR DANS LA SUITE T(1:N+K)'
         CALL ARRET(9878)
        ENDIF
    3  CONTINUE
      ENDIF
C CALCUL DE IX TEL QUE T(IX)=<X<T(IX+1)
      DO 4 I=N,K,-1
       IF (DBLE(T(I)).LE.X) GOTO 5
    4 CONTINUE
    5 CONTINUE
      IX = I
C INITIALISATION DE FBS(1:N,1:KD+1)
      CALL AZEROD(N,KD+1,1,FBS)
      FBS(IX,1) = 1.D0
C BOUCLE POUR CALCULER, PAR RECURRENCE, LES FONCTIONS B-SPLINES
      IF (L.EQ.1) RETURN
      DO 6 LL=2,L
      DO 6 I=IX-LL+1,IX
       IF (T(I).NE.T(I+LL-1)) THEN
        C1 = 1.D0/DBLE(T(I+LL-1)-T(I))
       ELSE
        C1 = 0.D0
       ENDIF
       IF (I.NE.N.AND.T(I+1).NE.T(I+LL)) THEN
        C2 = 1.D0/DBLE(T(I+LL)-T(I+1))
       ELSE
        C2 = 0.D0
       ENDIF
       DO 6 KK=MIN(KD+1,LL),1,-1
        FBS(I,KK) = C1*(X-DBLE(T(I)))*FBS(I,KK)
        IF (KK.NE.1) FBS(I,KK) = FBS(I,KK)+C1*DBLE(KK-1)*FBS(I,KK-1)
        IF (I.NE.N) THEN
         FBS(I,KK) = FBS(I,KK)+C2*(DBLE(T(I+LL))-X)*FBS(I+1,KK)
         IF (KK.NE.1) FBS(I,KK) = FBS(I,KK)-C2*DBLE(KK-1)*FBS(I+1,KK-1)
        ENDIF
    6 CONTINUE
      END
