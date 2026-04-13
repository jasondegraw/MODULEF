      SUBROUTINE MEMORY(NUFEN,ACTION,MENU)
C ======================================================================
C BUT: ACTION SUR LA MEMOIRE
C ======================================================================
C ENTREE:
C     NUFEN: NUMERO DE LA FENETRE OU L'ACTION EST DEMANDEE
C     ACTION : ON  --> ACTIVER LA MEMOIRE
C              OFF --> DESACTIVER LA MEMOIRE
C              INIT--> INITILAISER LA MEMOIRE A INACTIF
C  POUR L'OPTION INIT:
C     MENU   : SI '' (VIDE) --> TOUS LES MENUS DE LA FENETRE
C              SINON SEULEMENT LE MENU INDIQUE DANS MENU
C ======================================================================
C     A.GOLGOLAB  FEV 1989
C ======================================================================
C
      PARAMETER(MAXFEN=4,MAXMEN=60,MAXITE=25,MAXGME=150)
      INTEGER NBFEIN
      REAL XMINFE(MAXFEN),XMAXFE(MAXFEN),YMINFE(MAXFEN),YMAXFE(MAXFEN)
      REAL HAUTXT(MAXFEN)
      INTEGER NBRMEN(MAXFEN),ITEICD(MAXGME,MAXITE)
      LOGICAL ISACT(MAXGME,MAXITE),MEMOFE(MAXFEN)
      CHARACTER*20 NOMMEN(MAXFEN,MAXMEN)
      INTEGER NUMMEN(MAXFEN,MAXMEN)
      INTEGER ITEMEN(MAXGME)
      CHARACTER*20 EXPITE(MAXGME,MAXITE)
      CHARACTER*20 ITEHLP(MAXGME,MAXITE)
      INTEGER NIVARB(MAXFEN)
      CHARACTER*20 ARBRE(MAXFEN,MAXITE)
      INTEGER NIVTXT(MAXFEN),MENAFF(MAXFEN)
      COMMON/INTNUM/NBFEIN,XMINFE,XMAXFE,YMINFE,YMAXFE,NUMMEN,ITEMEN,
     +              NIVARB,NBRMEN,HAUTXT,NIVTXT,MENAFF
      COMMON/INTCAR/NOMMEN,EXPITE,ARBRE
      COMMON/INTHLP/ITEHLP
      COMMON/INTADD/MEMOFE,ISACT,ITEICD
C =====================================================================
C
      INTEGER NUFEN
      CHARACTER*(*) ACTION,MENU
      CHARACTER*(20) ACT
C
      IF ( NUFEN .GT. MAXFEN ) CALL TILT
C
      ACT = ' '
      ACT = ACTION
      CALL CORREC(ACT)
C
      IF ( ACT .EQ. 'ON' ) THEN
         MEMOFE(NUFEN) = .TRUE.
      ELSE IF ( ACT .EQ. 'OFF' ) THEN
         MEMOFE(NUFEN) = .FALSE.
      ELSE IF ( ACT .EQ. 'INIT' ) THEN
         L = LENSTR(MENU)
         IF ( L.NE. 0 ) THEN
C           === INIT D'UN MENU SEULEMENT ===
            CALL QELFEN(MENU,NUFENN,NUMEN,NUGLO)
            IF ( NUFENN .EQ. 0 ) THEN
               PRINT*,'>> WARNING MEMORY: MENU NON RETROUVE : ',MENU
               RETURN
            ENDIF
            NBIT = ITEMEN(NUGLO)
            DO 3 J = 1 , NBIT
               ISACT(NUGLO,J) = .FALSE.
    3       CONTINUE
            IF ( MENAFF(NUFENN) .EQ. NUMEN ) CALL AFFMEN(MENU)
            RETURN
         ENDIF
C
         NBMEN = NBRMEN(NUFEN)
         DO 1 N = 1  , NBMEN
            NUGLO = NUMMEN(NUFEN,N)
            NBIT = ITEMEN(NUGLO)
            DO 2 J = 1 , NBIT
               ISACT(NUGLO,J) = .FALSE.
    2       CONTINUE
    1    CONTINUE
      ELSE
         CALL TILT
      ENDIF
      END
