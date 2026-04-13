      SUBROUTINE BSPLI2(VF,N,K,T,C1,C2,TAU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: CONSTRUCTION DE LA SUITE DE COORDONNEES T(1:N+K) DES POINTS DE
C ---  RACCORD DES FONCTIONS B-SPLINES.
C
C PARAMETRES D'ENTREE:
C -------------------
C  VF     = CARACTERISATION DE LA COORDONNEE ET DE LA FONCTION
C  K      = ORDRE DES FONCTIONS DE BASE B-SPLINES
C  N      = NOMBRE DE COORDONNEES DES POINTS D'INTERPOLATION
C  C1, C2 = EXTREMITES DES COORDONNEES
C
C PARAMETRES DE SORTIE:
C --------------------
C  T = SUITE DE COORDONNEES T(1:N+K) DES POINTS DE RACCORD DES
C      FONCTIONS B-SPLINES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: F. PALMA, INRIA ET UNIV. MALAGA, MAI-87.
C ....................................................................
      CHARACTER VF*2,COOR*8
      DIMENSION T(N+K),TAU(N)
C
 1000 FORMAT(' ** NOMBRE DES ',A,'S: ',I2)
 1010 FORMAT(' ** VALEURS DES ',A,'S:')
 1020 FORMAT(4X,'T',A,'(',I2,') = ',E14.7)
C INITIALISATION
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      IF (VF(1:1).EQ.'X') COOR = 'ABSCISSE'
      IF (VF(1:1).EQ.'Y') COOR = 'ORDONNEE'
      IF (IMPRE.GE.5) WRITE(IMPRIM,1000) COOR,N+K
C CAS K=0, INITIALISATION
      IF (K.EQ.0) THEN
       T(1) = 0.
C CAS K>0, CONSTRUCTION DE LA SUITE
      ELSE
       DO 1 I=1,K
        T(I)   = C1
        T(N+I) = C2
    1  CONTINUE
       IF (K.LT.N) THEN
        IF (K.EQ.1) THEN
         DO 2 I=2,N
          T(I) = (TAU(I-1)+TAU(I))/2.
    2    CONTINUE
        ELSE
         DO 3 I=K+1,N
          T(I) = 0.
          DO 4 J=1,K-1
           T(I) = T(I)+TAU(I-J)
    4     CONTINUE
          T(I) = T(I)/REAL(K-1)
    3    CONTINUE
        ENDIF
       ENDIF
      ENDIF
C IMPRESSION
      IF (IMPRE.GE.7) THEN
       WRITE(IMPRIM,1010) COOR
       DO 5 I=1,N+K
        WRITE(IMPRIM,1020) VF,I,T(I)
    5  CONTINUE
      ENDIF
      END
