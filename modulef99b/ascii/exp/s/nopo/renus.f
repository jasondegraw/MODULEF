      SUBROUTINE RENUS(NUME,NE,NUMC,NP,NUMS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C            S.P. RENUS
C            ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : RENUMEROTER LES SOMMETS DE NUME
C  ---    DONNER LA CORRESPONDANCE ENTRE LES NUMEROS
C  IN   :
C  --
C  NUME  : TYPE , SD , NUMEROS GLOBAUX DES NBSOME(TYPE) SOMMETS
C  NE    : NOMBRE D' ELEMENT
C  OUT  :
C  ---
C  NUMC  : TABLEAU DE CORRESPONDANCE GLOBAL => LOCAL
C  NP    : NOMBRE DE POINTS DISTINCTS
C  NUMS  : TYPE , SD , NUMEROS LOCAUX DES SOMMETS
C  ...................................................................
C
      DIMENSION NUME(*),NUMC(*),NUMS(*)
      IAUX = 1
      IDEC = 1
      DO 2 J=1,NE
         NTYP = NUME(IDEC)
         LONG = NBSOME(NTYP)
         DO 1 K=1,LONG
            NUMC(IAUX + K - 1 ) = NUME(IDEC + K + 1 )
    1    CONTINUE
         IDEC = IDEC + LONG + 2
         IAUX = IAUX + LONG
    2 CONTINUE
      LTAB = IDEC - 1
      LAUX = IAUX - 1
C
C   REMPLIR AVEC -100 LES VALEURS DEJA TROUVEES
C   -------------------------------------------
      KTEST = NUMC(1)
      IDEB = 2
   20 CONTINUE
      DO 22 J=IDEB,LAUX
         IF ( NUMC(J) .EQ. KTEST ) NUMC(J) = -100
   22 CONTINUE
      K = 0
      DO 23 J=IDEB,LAUX
         K = K + 1
         IF ( NUMC(J) .NE. -100 ) GO TO 24
   23 CONTINUE
   24 CONTINUE
      KTEST = NUMC(J)
      IDEB  = IDEB + K
      IF ( IDEB .GE. LAUX ) GO TO 25
      GO TO 20
C
   25 CONTINUE
      CALL COMPR2(NUMC,LAUX,NCOMPR)
      NP   = LAUX
C
      CALL TRTATA(NUME,NUMS,LTAB)
      IDEC = 1
      DO 9 J=1,NE
         NTYP = NUMS(IDEC)
         LONG = NBSOME(NTYP)
         DO 8 K=1,LONG
            IND = NUME(IDEC + K + 1 )
            KK = 0
            DO 80 L=1,NP
               IF ( NUMC(L) .EQ. IND ) KK = L
   80       CONTINUE
            NUMS(IDEC + K + 1 ) = KK
    8    CONTINUE
      IDEC = IDEC + LONG + 2
    9 CONTINUE
      END
