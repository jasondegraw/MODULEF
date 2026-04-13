      SUBROUTINE TRTEMM(M,XM,DM,MAI2,MAI3,MAIC,COOR4,MAIL,NFTAE,
     +         IASTR,IATAE,NFMAIL)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CHARGEMENT DE LA SOLUTION POUR LA VISULAISATION DE LA
C        TEMPERATURE ELEMENT NON CONFORME  EN DIMENSION 2
C  ---
C  EN SORTIE TOUTES LES INFORMATIONS SONT DANS LE TABLEAU M A L'ADRESSE
C         IASTR
C       ON TROUVE EN SEQUENCE DE 1 A NOMBRE D'ELEMENTS
C          LE TYPE D'INTERPOLATION
C            0 ELEMENT DE DEGRES 0 MQ10 MT10
C            1 ------ QUANDRANGULAIRE DE DEGRES 1 MQ21
C            2 ------ TRIANGULAIRE    ----------- MT21
C            -1 ON PASSE L'ELEMENT
C          LA VALEUR DU FLUX AUX SOMMETS ELEMENT DE DEGRES 0
C          -----------------------------  ET AU MILIEU DU QUADRANGLE
C          POUR L'ELEMENT MQ21
C          ----------------------------- ET AUX MILIEUX DES ARETES
C          ------------- MT21
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
      DIMENSION M(*),XM(*),COOR4(*),IATAE(*)
      DIMENSION NOPOI(20),NONO(20),COORP(60)
      INTEGER MAI2(*),MAI3(*),MAIC(*),MAIL(*)
      DOUBLE PRECISION DM(*)
   96 FORMAT(' %% ERREUR TRTEMM: LA S.D TAE NE CONTIENT UNE TEMPERATURE'
     +         )
   97 FORMAT(' %% ERR0R TRTEMM: LA D.S TAE NOT CONTAIN A TEMPERATURE')
   98 FORMAT(' %% ERREUR TRTEMM : LA S.D TAE DOIT ETRE EN DOUBLE ',
     +         'PRECISION')
   99 FORMAT(' %% ERREUR TRTEMM : THE D.S TAE MUST BE IN DOUBLE',
     +        ' PRECISION TYPE')
  100 FORMAT(' VISUALISATION IMPOSSIBLE LA S.D TAE N''EST PAS CONFORME')
  101 FORMAT(' VISUALISATION NOT POSSIBLE THE D.S TAE ISN''T',
     +       ' CONFORMABLE')
        IAT2 = IATAE(3)
        IAT5 = IATAE(6)
        IAT6 = IATAE(7)
        NE = M( IAT2 )
        NOPFI = MAI2(12)
        DIRMAX = -IINFO('GRAND')
        DIRMIN =  IINFO('GRAND')
C
        CALL MAXTAM(M,IASTR,LSTR)
        LSTR = LSTR - 12
        CALL READRE(2,':STR',IASTR,LSTR,M,NRET)
C
        LSTR = LSTR / 4
        IAC1 = IASTR +  LSTR
        IAC2 = IAC1  + 2 * LSTR
C
C
        IA = 1
        IPOIN = 0
        DO 93 N = 1,NE
           READ (NFTAE) LE,(M(IAT5-1+I),I=1,LE)
           READ (NFTAE) LE,NMAS1,(M(IAT6-2+I),I=2,LE)
           IF ( NOPFI .EQ. 1 ) READ (NFMAIL) LE,(MAIL(J),J=1,LE)
          CALL CLMAI5(MAI2,MAIC,MAIL,COOR4,IA,NTYE,NDSDE,
     +                  NNO,NONO,NPO,NOPOI,COORP,M(1),NCGE,1)
           IF ( NCGE .EQ. 3 ) NOPOI(4) = 0
           NEL = M(IAT6)
           IF (NEL .NE. N) GOTO 93
           NOREMO = M(IAT6+ 4)
           IF (NOREMO .NE. -2) THEN
           IMPRIM = IINFO('I')
           ILANG = IINFO('LANGUE')
           IF (ILANG .EQ. 1) THEN
             WRITE(IMPRIM,97)
           ELSE
             WRITE(IMPRIM,96)
           ENDIF
           GOTO 2000
           ENDIF
           NTY2 = M(IAT6+6)
           IF (NTY2 .NE. 5) THEN
           IMPRIM = IINFO('I')
           ILANG = IINFO('LANGUE')
           IF (ILANG .EQ. 1) THEN
             WRITE(IMPRIM,99)
           ELSE
             WRITE(IMPRIM,98)
           ENDIF
           GOTO 2000
           ENDIF
           NDSM  = M( IAT6 + 7)
           NC1  = M( IAT6 + 8)
C
C        LES TABLEAUX EFFECTIFS SONT TAE62( NDSM, NP)
C                                    TAE63( NDSM, NC, NP)
C        DECALAGE DE TAE62 ET TAE63
           IASIT3 = M( IAT6 + 2 )
C           IASIT2 = M( IAT6 + 1 )    OPTIM
           IADEB2 = IAT6 + IASIT3 - 1
           IADEB2 = IADEB2/2
C
C        STOCKAGE DES NC1 COORDONNEES
C
              IPOS =  NDSMT + IADEB2
              IF (NC1 .EQ. 1) THEN
                 M(IAC1 + N - 1) = 0
                 XM(IAC2 + IPOIN) = DM(IPOS)
                 DIRMAX = MAX(DIRMAX,XM(IAC2 + IPOIN))
                 DIRMIN = MIN(DIRMIN,XM(IAC2 + IPOIN ))
                 IPOIN = IPOIN + 1
              ELSE
C                INTERPOLATION AUX SOMMETS
                IF (NC1 .EQ. 3) THEN
                 M(IAC1 + N - 1 ) = 2
                 IPOS1 = IPOS + NDSM
                 IPOS2 = IPOS + 2*NDSM
                 XM(IAC2 + IPOIN+1) =DM (IPOS) + DM(IPOS1)
     +                       - DM(IPOS2)
                 XM(IAC2 + IPOIN+2) =DM (IPOS1) + DM(IPOS2)
     +                       - DM(IPOS)
                 XM(IAC2 + IPOIN) =DM (IPOS2) + DM(IPOS)
     +                       - DM(IPOS1)
                  XM(IAC2 + IPOIN + 3) = DM(IPOS)
                  XM(IAC2 + IPOIN + 4) = DM(IPOS1)
                  XM(IAC2 + IPOIN + 5) = DM(IPOS2)
                 DO 11 IV = 0 ,5
                  DIRMAX = MAX(DIRMAX,XM(IAC2 + IPOIN + IV))
                  DIRMIN = MIN(DIRMIN,XM(IAC2 + IPOIN + IV))
   11            CONTINUE
                 IPOIN = IPOIN + 6
               ELSE  IF (NC1 .EQ. 4) THEN
C
C             INTERPOLATION AU SOMMETS + VALEUR AU MILIEU DU QUADRANGLE
                 M(IAC1 + N - 1 ) = 1
                 IPOS1 = IPOS + NDSM
                 IPOS2 = IPOS + 2*NDSM
                 IPOS3 = IPOS + 3*NDSM
           XM(IAC2 + IPOIN) =1.866025*DM (IPOS) -.4999999* DM(IPOS1)
     +     +.1339745* DM(IPOS2) -.4999999* DM(IPOS3)
           XM(IAC2 + IPOIN+1) =1.866025*DM (IPOS1) -.4999999* DM(IPOS)
     +     +.1339745* DM(IPOS3) -.4999999* DM(IPOS2)
           XM(IAC2 + IPOIN+2) =1.866025*DM (IPOS2) -.4999999* DM(IPOS1)
     +     +.1339745* DM(IPOS) -.4999999* DM(IPOS3)
           XM(IAC2 + IPOIN+3) =1.866025*DM (IPOS3) -.4999999* DM(IPOS)
     +     +.1339745* DM(IPOS1) -.4999999* DM(IPOS2)
           XM(IAC2 + IPOIN+4) =(DM (IPOS3) + DM(IPOS) + DM(IPOS1) +
     +         DM(IPOS2) )/4
                 DO 12 IV = 0 ,4
                  DIRMAX = MAX(DIRMAX,XM(IAC2 + IPOIN + IV))
                  DIRMIN = MIN(DIRMIN,XM(IAC2 + IPOIN + IV))
   12            CONTINUE
                 IPOIN = IPOIN + 5
             ENDIF
           ENDIF
   93 CONTINUE
        VALMIN = DIRMIN
        VALMAX = DIRMAX
C        ---   COMPRESSION DE ':STR'    ---
C        ---  PARTIES 1 2 3
        CALL TRTATA( M(IAC1) , M(IASTR)   , NE)
        CALL TRTATA( M(IAC2) , M(IASTR+NE), IPOIN )
        LSTR = IPOIN +NE
        CALL READRE(2,':STR',IASTR,LSTR,M,NRET)
        RETURN
 2000 CONTINUE
C
C       SORTIE D'ERREUR
C
        CALL TUER(':STR',M)
        IF (ILANG .EQ. 1) THEN
          WRITE(IMPRIM,101)
        ELSE
          WRITE(IMPRIM,100)
        ENDIF
        IASTR = -1
      END
