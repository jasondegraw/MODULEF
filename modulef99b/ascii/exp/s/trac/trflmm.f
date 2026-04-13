      SUBROUTINE TRFLMM(M,XM,DM,MAI2,MAI3,MAIC,COOR4,MAIL,NFTAE,
     +         IASTR,IPOIN,IATAE,INDIC,NFMAIL,NUMREF,DIRMA1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CHARGEMENT DE LA SOLUTION POUR LA VISULAISATION DU FLUX
C  ---
C  EN SORTIE TOUTES LES INFORMATIONS SONT DANS LE TABLEAU M A L'ADRESSE
C         IASTR
C       ON TROUVE EN SEQUENCE
C    SI L 'ARETE N'EST PAS COURBE
C          LES COORDONNEES DES  MILIEU DES ARETES
C          LES NORMALES UNITAIRES AUX ARETES
C    SI L'ARETE EST COURBE ON A LES COORDONNEES DES
C    POINTS AU QUART ET AU 3/4 DE L'ARETE
C    ET LA NORMALE EN CES POINTS
C          LA VALEUR DU FLUX SUR TOUTES LES ARETES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
      DIMENSION M(*),XM(*),COOR4(*),IATAE(*),INDIC(*),NUMREF(*)
      DIMENSION NOPOI(20),NONO(20),COORP(60)
      INTEGER MAI2(*),MAI3(*),MAIC(*),MAIL(*)
      DOUBLE PRECISION DM(*)
  100  FORMAT(' %% ERREUR TRFLMM: LA S.D TAE NE CONTIENT PAS ',
     +       ' UNE REPRESENTATION DES FLUX : CHANGER DE S.D')
  101 FORMAT(' %% ERROR TRFLMM: THE D.S TAE DON''T CONTAIN THE FLOW'
     +       ,' CHANGE THE D.S')


        IAT2 = IATAE(3)
        IAT5 = IATAE(6)
        IAT6 = IATAE(7)
        NE = M( IAT2 )
        NOPFI = MAI2(12)
C
        CALL MAXTAM(M,IASTR,LSTR)
        LSTR = LSTR - 12
        CALL READRE(2,':STR',IASTR,LSTR,M,NRET)
C
        LSTR = LSTR / 7
        IAC1 = IASTR + 2 * LSTR
        IAC2 = IAC1  + 2 * LSTR
        IAC3 = IAC2  + 2 * LSTR
C
        DIRMAX = 0.D0
C
        IA = 1
        IPOIN1 = 0
        IPOIN = 0
        DO 93 N = 1,NE
           READ (NFTAE) LE,(M(IAT5-1+I),I=1,LE)
           READ (NFTAE) LE,NMAS1,(M(IAT6-2+I),I=2,LE)
           IF ( NOPFI .EQ. 1 ) READ (NFMAIL) LE,(MAIL(J),J=1,LE)
          CALL CLMAI5(MAI2,MAIC,MAIL,COOR4,IA,NTYE,NDSDE,
     +                  NNO,NONO,NPO,NOPOI,COORP,M,NCGE,1)
           IF ( NCGE .EQ. 3 ) NOPOI(4) = 0
C        ---   SELECTION DES ELEMENTS A TRAITER   ---
           CALL SELECC(IELEM,N,INDIC,LINDIC,NDSDE,IELSEC)
           IF ( IELSEC .EQ. 0 ) GO TO 93
C        ---      TYPE DU TABLEAU DES CONTRAINTES     ---
           NEL = M(IAT6)
           NOREMO = M(IAT6 + 4)
           IF (NOREMO .NE. -3) THEN
             IMPRIM = IINFO('I')
             ILANG = IINFO('I')
             IF (ILANG .EQ. 1) THEN
               WRITE(IMPRIM,101)
             ELSE
               WRITE(IMPRIM,100)
             ENDIF
             CALL TUER(':STR',M)
             IASTR = -1
             RETURN
            ENDIF
           IF (NEL .NE. N) GOTO 93
           NOINTP = M(IAT6+ 9)
           NTY2 = M(IAT6+6)
           NFAR  = M( IAT6 + 5 )
           NDSM = M( IAT6 + 7 )
C
C        LES TABLEAUX EFFECTIFS SONT TAE62( NDSM, NP)
C                                    TAE63( NDSM, NC, NP)
C        DECALAGE DE TAE62 ET TAE63
           IASIT3 = M( IAT6 + 2 )
           IASIT2 = M( IAT6 + 1 )
           IADEB1 = IAT6 + IASIT2 - 1
           IADEB2 = IAT6 + IASIT3 - 1
           IF (NTY2 .EQ. 5) IADEB2 = IADEB2/2
C
C      ON A BESOIN DE CONNAITRE LA VALEUR DU FLUX
C     LES COORDONNEES DU POINTS OU L'ON REPRESENTE LE FLUX
C     LA NORMALE A L'ARETE
C      POUR LES INTERPOLATIONS D'ORDRE 1 ON DESSINERA LE FLUX
C      AU MILIEU DE L'ARETE : NOINTP = 0
C      POUR LES INTERPOLATIONS D'ORDRE 2 AVEC ELEMENT COURBE ON LE
C      REPRESENTE AUX QUARTS ET AU 3/4 DE L'ARETE : PRECAUTION POUR LES
C      COURBES  : NOINTP = 1
C
           IF (NOINTP .EQ. 0) THEN
             DO 92 NB = 1 ,NFAR
C
C           ADRESSE DE TAE63(I,J,K) = (K-1)*NDSM*NC + (J-1)*NDSM + I
C
              NBPO1 = (NB-1)*NDSM + NDSMT + IADEB2
C
C         SI NUMREF(1) <>0 VISUALISATION PARTIELLE
C
               IF (NUMREF(1) .NE. 0 ) THEN
                  IF (NUMREF(1) .LT. 0) THEN
                    IF (M(IADEB1 + 2*NB ) .EQ. 0 ) GOTO 92
                  ELSE
                    DO 96 II = 1 , NUMREF(1)
                      IF (M(IADEB1 + 2*NB ) .EQ. NUMREF(II+1)) GOTO 97
   96               CONTINUE
                    GOTO 92
   97               CONTINUE
                  ENDIF
               ENDIF
C
C         CALCUL DU POINT MILIEU
C
               N1 = NB + 1
               IF (N1 .GT. NFAR) N1 = 1
             XM(IAC1 + IPOIN1)  =  (COORP(2*N1 - 1) + COORP(2*NB -1))/2
               XM(IAC1 + IPOIN1 + 1)  =  (COORP(2*N1) + COORP(2*NB))/2
C
C          CALCUL DE LA NORMALE RENTRANTE (-YY,XX)
C
               XX = COORP(2*N1) - COORP(2*NB)
               YY = -(COORP(2*N1 -1) - COORP(2*NB - 1))
               DN = SQRT(XX**2+YY**2)
               XM(IAC2 + IPOIN1)  =  XX / DN
               XM(IAC2 + IPOIN1 + 1)  = YY / DN
C
C           CHARGEMENT DU FLUX
C
               IF ( NTY2 .EQ. 2) THEN
                   XM(IAC3 + IPOIN) = XM(NBPO1)
               ELSE
                   XM(IAC3 + IPOIN) = DM(NBPO1)
               ENDIF
               DIRMAX = MAX(DIRMAX,ABS(XM(IAC3 + IPOIN)))
               IPOIN = IPOIN + 1
               IPOIN1 = 2*IPOIN
   92        CONTINUE
           ELSE IF (NOINTP .EQ. 1) THEN
               IF ( NPO/NFAR .LE. 1) THEN
C
                PRINT* ,'CAS IMPOSSIBLE NOINTP = 1 ET NOMBRES DE POINTS'
                 PRINT*,' N''EST PAS DEUX FOIS SUPERIEUR AU NOMBRES'
                 PRINT*,' D''ARETES '
                 CALL ARRET(10)
               ENDIF
               DO 94 NB = 1 ,NFAR
C
C
C           ADRESSE DE TAE63(I,J,K) = (K-1)*NDSM*NC + (J-1)*NDSM + I
C
              NBPO1 = (NB-1)*NDSM + NDSMT + IADEB2
C
C         SI NUMREF(1) <>0 VISUALISATION PARTIELLE
C
               IF (NUMREF(1) .NE. 0 ) THEN
                  IF (NUMREF(1) .LT. 0) THEN
                    IF (M(IADEB1 + 2*NB ) .EQ. 0 ) GOTO 94
                  ELSE
                    DO 98 II = 1 , NUMREF(1)
                      IF (M(IADEB1 + 2*NB ) .EQ. NUMREF(II+1)) GOTO 99
   98               CONTINUE
                    GOTO 94
   99               CONTINUE
                  ENDIF
               ENDIF
C
C         CALCUL DES POINTS
C
               N1 = NFAR + NB
             XM(IAC1 + IPOIN1)  =  (COORP(2*N1 - 1) + COORP(2*NB -1))/2
               XM(IAC1 + IPOIN1 + 1)  =  (COORP(2*N1) + COORP(2*NB))/2
               N2 = NB + 1
               IF (N2 .GT. NFAR) N2 = 1
             XM(IAC1 + IPOIN1 + 2) =(COORP(2*N2 - 1) + COORP(2*N1 -1))/2
               XM(IAC1 + IPOIN1 + 3)  =  (COORP(2*N2) + COORP(2*N1))/2
C
C          CALCUL DE LA NORMALE RENTRANTE (-YY,XX)
C
               XX = -(COORP(2*N1) - COORP(2*NB))
               YY = COORP(2*N1 -1) - COORP(2*NB - 1)
               DN = SQRT(XX*2+YY*2)
               XM(IAC2 + IPOIN)  =  XX / DN
               XM(IAC2 + IPOIN + 1)  = YY / DN
               XX = -(COORP(2*N2) - COORP(2*N1))
               YY = COORP(2*N2 -1) - COORP(2*N1 - 1)
               DN = SQRT(XX*2+YY*2)
               XM(IAC2 + IPOIN + 2)  =  XX / DN
               XM(IAC2 + IPOIN + 3)  = YY / DN
C
C           CHARGEMENT DU FLUX
C
               IF ( NTY2 .EQ. 2) THEN
                  XM(IAC3 + IPOIN) = XM(NBPO1)
                  XM(IAC3 + IPOIN + 1) = XM(NBPO1)
               ELSE
                  XM(IAC3 + IPOIN) = DM(NBPO1)
                  XM(IAC3 + IPOIN + 1) = DM(NBPO1)
               ENDIF
               DIRMAX = MAX(DIRMAX,ABS(XM(IAC3 + IPOIN)))
               IPOIN = IPOIN + 2
               IPOIN1 = 2*IPOIN
   94        CONTINUE
          ENDIF
          IF (IPOIN .GT. LSTR) THEN
            PRINT*,' PLACE MEMEOIRE INSUFFISANTE STOP'
            CALL ARRET(93)
          ENDIF
   93 CONTINUE
        DIRMA1 = DIRMAX
C        ---   COMPRESSION DE ':STR'    ---
        LONG1 = 2 * IPOIN
        LONG2 = 2 * IPOIN
        LONG3 = IPOIN
C        ---  PARTIES 1 2 3
        CALL TRTATA( M(IAC1) , M(IASTR)                  , LONG1 )
        CALL TRTATA( M(IAC2) , M(IASTR+LONG1)            , LONG2 )
        CALL TRTATA( M(IAC3) , M(IASTR+LONG1+LONG2)      , LONG3 )
        LSTR = LONG1 + LONG2 + LONG3
        CALL READRE(2,':STR',IASTR,LSTR,M,NRET)
      END
