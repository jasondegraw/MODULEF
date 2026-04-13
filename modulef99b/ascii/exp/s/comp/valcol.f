      SUBROUTINE VALCOL(COL,NEQUI,VALEUR,VMIN,VMAX,VALBAS,NBCOBA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C IN  : NEQUI : NOMBRE D'EQUIPOTENTIELLES
C       VMIN, VMAX    = MIN ET MAX DES VALEURS
C OUT : COL(NEQUI)    = COULEUR DE CHAQUE EQUIPOTENTIELLE
C       VALEUR(NEQUI) = VALEUR CORRESPONDANTE DE CHAQUE EQUI
C       VALBAS(I)     = VALEUR DE LA I-EME COULEUR DE BASE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      LOGICAL ITEST,ISORT
      CHARACTER*4 OUINON
      INTEGER NEQUI
      INTEGER COL(NEQUI)
      INTEGER MAXCOL
      PARAMETER(MAXCOL=6666)
      INTEGER NBCOLO,I,J,K,KMIN,KMAX,COLOR,IDEB
      REAL RR,GG,BB,D,DMIN
      REAL R(0:MAXCOL),G(0:MAXCOL),B(0:MAXCOL)
      INTEGER MAXBAS
      PARAMETER(MAXBAS=7)
      REAL COLBAS(3,MAXBAS),DRVB(3,MAXBAS)
      REAL VALBAS(MAXBAS) , DVALEU(MAXBAS) , COULEU(3*24)
      INTEGER NUCOBA(MAXBAS)
      INTEGER N(MAXBAS-1)
      REAL VMIN,VMAX,EPS,VALEUR(NEQUI),VDIFF
      EXTERNAL ZFNDTC
      INTEGER  ZFNDTC
C     TEKTRO 4107
      DATA COULEU / 1. , 1. , 1. ,     1. , 0. , 1. ,    .2 ,  .6 , 1. ,
     &              0. , 1. , 1. ,     0. , 1. , 0. ,    1. , 1.  , 0. ,
     &              1. , .5 , 0. ,     1. , 0. , 0.  ,
     &              1. , 1. , 1. ,         0.74531 , 0.51563 , 0.66328 ,
     &        0.59531, 0.58438, 0.71406,   0.35    , 0.65    , 0.95    ,
     &        0.361  , 0.761  , 0.361  ,   1.      , 1.      , 0.      ,
     &        1.     , 0.75   , 0.5    ,    1.      , 0.5     , 0.5    ,
     &          1. , 1. , 1. ,       1. , 0. , 1. ,     0. , 0. , 1. ,
     &          0. , 1. , 1. ,       0. , 1. , 0. ,     1. , 1. , 0. ,
     &          1. , .5 , 0. ,       1. , 0. ,  0. /
C 1000   FORMAT( 74('.'),/,
C     &  '|',15X,'COULEURS DE BASE ET NUMEROS CORRESPONDANTS',14X,' |',
C     &  /,'| BLANC(0) MAJENT(1) BLEU(2) CYAN(3) VERT(4) JAUNE(5) ',
C     &  'ORANGE(6) ROUGE(7) |',/,74('.') )
C1001  FORMAT('|',31X,'CHOIX FAIT',31X,'|',/,
C     &  '| VALEUR   |  ',7(F8.1),'   |',/,
C     &  '| COULEUR  |  ',7(I6,2X),'   |')
C 1002 FORMAT('  VOULEZ-VOUS CHANGER ? (OUI/NON) ' )
C 1004 FORMAT(' --> NUMERO DE COULEUR ASSOCIE A LA VALEUR MINIMUM = ?')
C 1005 FORMAT(' --> ',I1,'-EME VALEUR = ?  ; NUMERO COULEUR ASSOCIE = ')
C 1006 FORMAT(' --> NUMERO DE COULEUR ASSOCIE A LA VALEUR MAXIMUM = ?')
C
      IF ( ABS(VMIN) .LT. 1.E-03 ) VMIN = 0.
      IF ( ABS(VMAX) .LT. 1.E-03 ) VMAX = 0.
      CALL INBCOL(NBCOLO)
      NBCOLO=MIN(NBCOLO,MAXCOL)
      IF( NBCOLO .LT. 7 ) THEN
        VDIFF = ( VMAX - VMIN ) / (NEQUI - 1)
        DO 1 J = 1 , NEQUI-1
          VALEUR(J) = VMIN + VDIFF * ( J - 1 )
 1      CONTINUE
        VALEUR(NEQUI) = VMAX
      ELSE
        CALL INICOL
        CALL INQTBC(R,G,B,0,NBCOLO-1)
        CALL SETTBC(R,G,B,0,NBCOLO-1,IRES)
C ---   REMPLIR N(I) (NOMBRE D'INTERVALS ENTRE 2 COULEURS)
        NINTER = (NEQUI-MAXBAS) / (MAXBAS-1)
        NRESTE = MOD( (NEQUI-MAXBAS) , (MAXBAS-1) )
        N(MAXBAS-1) = NEQUI
        DO 2 I = 1 , MAXBAS-1-NRESTE
          N(I) = 1 + NINTER
          N(MAXBAS-1) = N(MAXBAS-1) - N(I)
 2      CONTINUE
        DO 3 I = MAXBAS-NRESTE , MAXBAS-2
          N(I) = 2 + NINTER
          N(MAXBAS-1) = N(MAXBAS-1) - N(I)
 3      CONTINUE
        N(MAXBAS-1) = N(MAXBAS-1) - 1
C ---   CHOIX DES COULEURS DE BASE. (COLBAS(3,7) EST DONNEE)
C        EPS = 1.E-02
        IF( VMIN .EQ. 0.  .AND. VMAX .EQ. 0. ) THEN
C         VMIN|--------|------|------0-------|------|------|VAMX
C           BLANC     BLANC  BLANC BLANC   BLANC  BLANC   BLANC
          DO 30 I = 1 , 7
            NUCOBA(I) = 0
            VALBAS(I) = 0.
 30       CONTINUE
        ELSEIF( VMIN .LT. 0.  .AND. VMAX .GT. 0. ) THEN
C         VMIN|--------|------|------0-------|------|------|VAMX
C           BLEU      CYAN   VERT  BLANC   JAUNE  ORANGE  ROUGE
          NUCOBA(1) = 2
          NUCOBA(2) = 3
          NUCOBA(3) = 4
          NUCOBA(4) = 0
          NUCOBA(5) = 5
          NUCOBA(6) = 6
          NUCOBA(7) = 7
          VALBAS(1) = VMIN
          VALBAS(2) = VMIN + ABS(VMIN) / 3.
          VALBAS(3) = VMIN + ABS(VMIN) * 2. / 3.
          VALBAS(4) = 0.
          VALBAS(5) = VMAX / 3.
          VALBAS(6) = VMAX * 2. / 3.
          VALBAS(7) = VMAX
        ELSE
C         VMIN|--------|------|------|-------|------|-------|VAMX
C          MAJENTA    BLEU  CYAN   VERT    JAUNE  ORANGE   ROUGE
          NUCOBA(1) = 1
          NUCOBA(2) = 2
          NUCOBA(3) = 3
          NUCOBA(4) = 4
          NUCOBA(5) = 5
          NUCOBA(6) = 6
          NUCOBA(7) = 7
          VALBAS(1) = VMIN
          VALBAS(2) = VMIN + ABS(VMAX-VMIN) / 6.
          VALBAS(3) = VMIN + ABS(VMAX-VMIN) * 2. / 6.
          VALBAS(4) = VMIN + ABS(VMAX-VMIN) * 3. / 6.
          VALBAS(5) = VMIN + ABS(VMAX-VMIN) * 4. / 6.
          VALBAS(6) = VMIN + ABS(VMAX-VMIN) * 5. / 6.
          VALBAS(7) = VMAX
        END IF
CC        IMPRIM = IINFO('I')
CC        WRITE(IMPRIM,1000)
CC        WRITE(IMPRIM,1001)  (VALBAS(I),I=1,MAXBAS),
CC     &                      (NUCOBA(II),II=1,MAXBAS)
CC 2000   WRITE(IMPRIM,1002)
CC        CALL LIBMAJ(OUINON)
CC        CALL REPONS(OUINON,ITEST,ISORT)
CC        IF (ISORT) GO TO 2000
CC        IF (ITEST) THEN
CC          WRITE(IMPRIM,1003)
CC          DO 3000 I = 1 , MAXBAS
CC            IF(I .EQ. 1) THEN
CC              WRITE(IMPRIM,1004)
CC              CALL LIBENT(NUCOBA(I))
CC            ELSEIF(I .LT. MAXBAS) THEN
CC              WRITE(IMPRIM,1005) I
CC              CALL LIBRSP(VALBAS(I))
CC              CALL LIBENT(NUCOBA(I))
CC            ELSEIF(I .EQ. MAXBAS) THEN
CC              WRITE(IMPRIM,1006)
CC              CALL LIBENT(NUCOBA(I))
CC            END IF
CC 3000     CONTINUE
CC         ENDIF
C ---   REMPLIR LES TABLEAUX VALEUR(NEQUI) ET COL(NEQUI)
        DO 4 I = 1 , MAXBAS
          COLBAS(1,I) = COULEU( 1 + 3*(NUCOBA(I)) )
          COLBAS(2,I) = COULEU( 2 + 3*(NUCOBA(I)) )
          COLBAS(3,I) = COULEU( 3 + 3*(NUCOBA(I)) )
 4      CONTINUE
        DO 6 I=1,MAXBAS-1
            DVALEU(I) = ( VALBAS(I+1)-VALBAS(I) ) / N(I)
          DO 5 K=1,3
            DRVB(K,I)=(COLBAS(K,I+1)-COLBAS(K,I))/N(I)
 5        CONTINUE
 6      CONTINUE
        IF(IRES.NE.0)THEN
C         TABLE DE COULEUR NON MODIFIABLE
C         ===============================
          I=0
          DO 10 J=1,MAXBAS-1
            IF(J .EQ. MAXBAS-1) THEN
              KMIN = 0
              KMAX = N(J)
            ELSE
              KMIN = 0
              KMAX = N(J) - 1
            END IF
            DO 11 K=KMIN,KMAX
C             VA DE C1 A C2-EPS  EN RGB
              I=I+1
              VALEUR(I) = VALBAS(J) + DVALEU(J) * K
              RR=COLBAS(1,J)+DRVB(1,J)*K
              GG=COLBAS(2,J)+DRVB(2,J)*K
              BB=COLBAS(3,J)+DRVB(3,J)*K
C             RECHERCHE DE LA COULEUR LA PLUS PROCHE
              COL(I)=ZFNDTC(RR,GG,BB,R,G,B,NBCOLO)
   11       CONTINUE
   10     CONTINUE
          IF(I.LT.NEQUI)THEN
            PRINT*,'INIISO: BIZARD ON N''A PAS TOUT INITIALISE:'
     &          ,' I=',I,' NEQUI=',NEQUI
            K=0
            DO 13 J=I+1,NEQUI
              K=K+1
              COL(J)=COL(K)
   13       CONTINUE
          ENDIF
        ELSE
C         TABLE DE COULEUR MODIFIABLE
C         ===========================
          I=0
C         DECALAGE DUE A INICOL (ON UTILISE LES 17 PREMIERE COULEURS
C                                 POUR LES REFERENCES)
          IDEB=17
          DO 20 J=1,MAXBAS-1
            IF(J .EQ. MAXBAS-1) THEN
              KMIN = 0
              KMAX = N(J)
            ELSE
              KMIN = 0
              KMAX = N(J) - 1
            END IF
            DO 21 K=KMIN,KMAX
C             VA DE C1 A C2-EPS  EN RGB
              I=I+1
              VALEUR(I) = VALBAS(J) + DVALEU(J) * K
              IDEB=MOD(IDEB,NBCOLO)+1
              R(IDEB)=COLBAS(1,J)+DRVB(1,J)*K
              G(IDEB)=COLBAS(2,J)+DRVB(2,J)*K
              B(IDEB)=COLBAS(3,J)+DRVB(3,J)*K
              COL(I)=IDEB
   21       CONTINUE
   20     CONTINUE
          IF(I.LT.NEQUI)THEN
            PRINT*,'INIISO: BIZARD ON N''A PAS TOUT INITIALISE:'
     &          ,' I=',I,' NEQUI=',NEQUI
            K=0
            DO 22 J=I+1,NEQUI
              K=K+1
              COL(J)=COL(K)
   22       CONTINUE
          ENDIF
          CALL SETTBC(R,G,B,0,NBCOLO-1,IRES)
        ENDIF
      ENDIF
      END
