      SUBROUTINE TRCOAW(M,XM,DM)
C **********************************************************************
C
C  BUT:
C    APPEL CONVERSATIONNEL DE TRCOAC.
C
C  ENTREE:
C    M,XM,DM = SUPER TABLEAU.
C    FICHIER CONTENANT UNE S.D. NOPO 2D OU 3D.
C
C  SORTIE:
C      FICHIER(S) CONTENANT UNE(DES) S.D. NOPO 2D OU 3D CORRESPONDANT
C    AUX ARETES (2D) OU FACES (3D) DE REFERENCE(S) DONNEE(S).
C
C  REMARQUE:
C    LES DONNEES SONT LUES SUR LE LECTEUR STANDARD.
C
C **********************************************************************
C
C  PROGRAMMEURS: M. AUBOURG - E. MAROUBY - I.R.C.O.M. LIMOGES
C                TEL: 55 45 73 51 - SEPTEMBRE 1987
C
C **********************************************************************
C
      INTEGER M(*)
      REAL XM(*)
      DOUBLE PRECISION DM(*)
C
      INTEGER IINFO
C
      INTEGER FRANC,INTER
      PARAMETER (FRANC=0)
      INTEGER NFNOPE,NFNOPS,NINOPE
      PARAMETER (NFNOPE=10, NFNOPS=11, NINOPE=0,NBREFM=100)
C
      INTEGER IMPRIM,LNOPOE,IOSTAT,NINOPS,REF(NBREFM),LNOPOS
      LOGICAL FRANCA,INTERA,ERREUR,ENCORE
      CHARACTER*80 NOPOE,NOPOS,OUINON*4
C
      IMPRIM = IINFO('IMPRIMANTE')
      FRANCA = FRANC .EQ. IINFO('LANGUE')
C
      IF ( FRANCA ) THEN
        WRITE (IMPRIM,10001)
      ELSE
        WRITE (IMPRIM,20001)
      END IF
C
C     BOUCLE SUR LES S.D.E. NOPO.
C     --------------------------
  100 CONTINUE
C
C       LECTURE DU NOM DU FICHIER CONTENANT LA S.D.E. NOPO.
C       --------------------------------------------------
  200   CONTINUE
          IF ( FRANCA ) THEN
            WRITE (IMPRIM,10002)
          ELSE
            WRITE (IMPRIM,20002)
          END IF
C
          CALL LIBCAR(NOPOE)
          LNOPOE = INDEX(NOPOE,' ') - 1
          ERREUR = LNOPOE .LE. 0
C
          IF ( ERREUR ) THEN
            IF ( FRANCA ) THEN
              WRITE (IMPRIM,10003)
            ELSE
              WRITE (IMPRIM,20003)
            END IF
          ELSE
C
C           OUVERTURE DU FICHIER CONTENANT LA S.D.E. NOPO.
C           ---------------------------------------------
            CALL OUVRIR(NFNOPE,NOPOE(1:LNOPOE),
     +                  'SEQUENTIAL,UNFORMATTED',0,IOSTAT)
            ERREUR = IOSTAT .NE. 0
            IF ( ERREUR ) THEN
              IF ( FRANCA ) THEN
                WRITE (IMPRIM,10004) IOSTAT
              ELSE
                WRITE (IMPRIM,20004) IOSTAT
              END IF
            END IF
          END IF
C
        IF ( ERREUR ) GO TO 200
C
        IF ( ERREUR ) THEN
          CALL ARRET(88)
        END IF
C
C       BOUCLE SUR LES S.D. A EXTRAIRE.
C       ------------------------------
        NINOPS = 0
  300   CONTINUE
          NINOPS = NINOPS + 1
C
C         LECTURE DU NOMBRE DE REFERENCE.
C         ------------------------------
          IF ( FRANCA ) THEN
            WRITE (IMPRIM,10009)
          ELSE
            WRITE (IMPRIM,20009)
          END IF
          CALL LIBENT(NBREF)
          IF ( NBREF .LE. 0) THEN
             GOTO 600
          ELSE
             NBREF = MIN (NBREF,100)
          ENDIF
C
C
C         LECTURE DU NUMERO DE REFERENCE.
C         ------------------------------
          DO 301 JJ = 1 , NBREF
            IF ( FRANCA ) THEN
             WRITE (IMPRIM,10005) JJ
            ELSE
             WRITE (IMPRIM,20005) JJ
            END IF
            CALL LIBENT(REF(JJ))
  301     CONTINUE
C
C         LECTURE DU NOM DU FICHIER POUR CONTENIR LA S.D.S. NOPO.
C         ------------------------------------------------------
  400     CONTINUE
            IF ( FRANCA ) THEN
              WRITE (IMPRIM,10006)
            ELSE
              WRITE (IMPRIM,20006)
            END IF
C
            CALL LIBCAR(NOPOS)
            LNOPOS = INDEX(NOPOS,' ') - 1
            ERREUR = LNOPOS .LE. 0
C
            IF ( ERREUR ) THEN
              IF ( FRANCA ) THEN
                WRITE (IMPRIM,10003)
              ELSE
                WRITE (IMPRIM,20003)
              END IF
            ELSE
C
C             OUVERTURE DU FICHIER POUR CONTENIR LA S.D.S. NOPO.
C             ---------------------------------------------
              CALL OUVRIR(NFNOPS,NOPOS(1:LNOPOS),
     +                    'SEQUENTIAL,UNFORMATTED',0,IOSTAT)
              ERREUR = IOSTAT .NE. 0
              IF ( ERREUR ) THEN
                IF ( FRANCA ) THEN
                  WRITE (IMPRIM,10004) IOSTAT
                ELSE
                  WRITE (IMPRIM,20004) IOSTAT
                END IF
              END IF
            END IF
C
          IF ( ERREUR ) GO TO 400
C
          IF ( ERREUR ) THEN
            CALL ARRET(881)
          END IF
C
C         APPEL DE TRCOAC.
C         ---------------
          CALL TRCOAC(M,XM,DM,REF,NBREF,NFNOPE,NINOPE,NFNOPS,NINOPS)
C
C         FERMETURE DU FICHIER CONTENANT LA S.D.S. NOPO.
C         SUPPRESSION DE LA S.D.S. NOPO DE LA M.C.
C         ---------------------------------------------
          CLOSE (NFNOPS)
          CALL TUERSD(M,'NOPO',NINOPS,1)
C
C         TRAITEMENT EVENTUEL D'UNE AUTRE REFERENCE.
C         -----------------------------------------
  500     CONTINUE
            IF ( FRANCA ) THEN
              WRITE (IMPRIM,10007)
            ELSE
              WRITE (IMPRIM,20007)
            END IF
C
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ENCORE,ERREUR)
C
          IF ( ERREUR ) GO TO 500
C
          IF ( ERREUR ) THEN
            CALL ARRET(882)
          END IF
C
        IF ( ENCORE ) GO TO 300
C
C       FERMETURE DU FICHIER CONTENANT LA S.D.E. NOPO.
C       SUPPRESSION DE LA S.D.E. NOPO DE LA M.C.
C       ---------------------------------------------
        CLOSE (NFNOPE)
        CALL TUERSD(M,'NOPO',NINOPE,1)
C
C       TRAITEMENT EVENTUEL D'UNE AUTRE S.D.E. NOPO.
C       -------------------------------------------
  600   CONTINUE
          IF ( FRANCA ) THEN
            WRITE (IMPRIM,10008)
          ELSE
            WRITE (IMPRIM,20008)
          END IF
C
          CALL LIBMAJ(OUINON)
          CALL REPONS(OUINON,ENCORE,ERREUR)
C
        IF ( ERREUR ) GO TO 600
C
        IF ( ERREUR ) THEN
          CALL ARRET(883)
        END IF
C
      IF ( ENCORE ) GO TO 100
C
      RETURN
C
10001 FORMAT(1X,15('*')/' APPEL DE TRCOAC : ( EXTRACTION DE REFERENCE )'
     +       /1X,15('*')/)
10002 FORMAT(/' NOM DU FICHIER CONTENANT LA S.D.E. NOPO?')
10003 FORMAT(/' *** ERREUR: NOM DE FICHIER INCORRECT ***')
10004 FORMAT(/' *** ERREUR A L''OUVERTURE DU FICHIER *** CODE',I4)
10005 FORMAT(/' NUMERO DE LA REFERENCE ',I3,' ?')
10006 FORMAT(/' NOM DU FICHIER POUR CONTENIR LA S.D.S. NOPO?')
10007 FORMAT(/' AUTRE NUMERO DE REFERENCE? (O/N)')
10008 FORMAT(/' AUTRE S.D.E. NOPO? (O/N)')
10009 FORMAT(/' NOMBRE DE NUMEROS DE REFERENCES A EXTRAIRE')
C
20001 FORMAT(1X,15('*')/' TRCOAC RUNNING  : ( EXTRACTION OF REFERENCE) '
     +       /1X,15('*')/)
20002 FORMAT(/' FILE NAME OF THE INPUT NOPO D.S.?')
20003 FORMAT(/' *** ERROR : INCORRECT FILE NAME ***')
20004 FORMAT(/' *** OPEN FILE ERROR *** CODE',I4)
20005 FORMAT(/'  NUMBER OF THE REFERENCE ',I3,' ?')
20006 FORMAT(/' FILE NAME OF THE OUTPUT NOPO D.S.?')
20007 FORMAT(/' ANOTHER REFERENCE NUMBER? (Y/N)')
20009 FORMAT(/' NUMBER OF REFERENCES OF EXTRACT ?')
20008 FORMAT(/' ANOTHER INPUT NOPO D.S.? (Y/N)')
      END
