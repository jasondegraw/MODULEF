      SUBROUTINE POIARE(NBFAC,FAC,NBPOIN,POIN,LONG)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : DRESSER LA LISTE DES POINTS DES FACES FAC
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL G INRIA 1994   ( REMARQUE : DE POIFAC )
C     .................................................................
      INTEGER NBFAC,NBPOIN,LONG
      INTEGER FAC(4,*),POIN(LONG),I,J,K,IMK
C       (TEST INUTILE CAR FAIT DANS TRIAN2)
C      LONGU = 2 * NBFAC + 1
C      IF ( LONGU .GT. LONG ) THEN 
C         PRINT *,' %% POIARE : LONGUEUR INSUFFISANTE ',LONG,LONGU
C         NBPOIN = 0
C         RETURN
C      END IF
C
      NBPOIN = 0 
      DO 1 I=1,NBFAC 
         DO 2 J=1,2 
            NBPOIN = NBPOIN + 1
            POIN(NBPOIN) = FAC(J,I)
    2    CONTINUE
    1 CONTINUE
C  
      CALL TRIEN1(POIN,NBPOIN) 
C
      K = 0
      DO I=2,NBPOIN  
        IMK       = I - K
        POIN(IMK) = POIN(I)
        IF( POIN(IMK-1) .EQ. POIN(IMK) ) THEN
          K = K + 1
        ENDIF
      ENDDO
      NBPOIN = NBPOIN - K
      END
