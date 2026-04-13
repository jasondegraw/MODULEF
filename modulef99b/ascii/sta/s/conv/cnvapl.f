      SUBROUTINE CNVAPL(M,XM,NFDATA,DETAIL,NPOINT,NDLM,ICONT,IBACK)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE APNOPO
C  ---    MOT CLE 'LIGNE'
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  P-L GEORGE     INRIA 85
C  ....................................................................
      CHARACTER*68 TEXTE
      LOGICAL ITEST,ICONT,DETAIL
      DIMENSION M(*),XM(*)
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
C
C    MOT CLEF 'LIGN'
C    --------------
    1 IF ( DETAIL ) WRITE (IMPRIM,1000)
      WRITE (IMPRIM,1060)
      CALL LIBENT(IMPRE)
      CALL LIBENT(NDLM)
C
      IF ( NDLM .EQ. 0 ) THEN
         CALL REPONT(ILANG,ITEST,' %%  NDLM = 0                 ')
         IF ( ITEST ) RETURN
         GO TO 1
      END IF
C     --- ADRESSER DES TABLEAUX DE TRAVAIL   ---
      IALIG = 0
      IARAI = 0
      LONGLI = 5 * NDLM
      LONRAI = NDLM
      CALL READRE(1,'CNL1',IALIG,LONGLI,M,IRET)
      CALL READRE(2,'CNL2',IARAI,LONRAI,M,IRET)
      CALL MAXTAM(M,IAPIN,LONPIN)
      LONLIG = LONPIN / NDLM
      CALL READRE(1,'CNL3',IAPIN,LONPIN,M,IRET)
C
      IBACK = IBACK + 1
      WRITE (NFDATA,1070) IMPRE,NDLM
      IF ( DETAIL ) WRITE (IMPRIM,1010)
      WRITE(NFDATA,1050)
      IBACK = IBACK + 1
      IAL  = IALIG
      IAR  = IARAI
      DO 6 J1 = 1,NDLM
         WRITE (IMPRIM,1015) J1
         CALL LIBENT(NOELIG)
         IF ( NOELIG .LE. 0 ) THEN
            ICONT = .FALSE.
            CALL TUER('CNL1',M)
            CALL TUER('CNL2',M)
            CALL TUER('CNL3',M)
            RETURN
         END IF
         CALL LIBENT(NEXTR1)
         CALL LIBENT(NEXTR2)
         CALL LIBENT(NOREFL)
         CALL LIBENT(NFFRON)
         IF ( NFFRON .GT. 0 ) THEN
            WRITE (IMPRIM,1011) NOREFL,J1
         END IF
         CALL LIBRSP(RAISON)
         IF ( ICONT ) THEN
            IF ( NOELIG .LT. 2 ) THEN
               WRITE (IMPRIM,1030) NOELIG
               WRITE (IMPRIM,1080)
               CALL LIBENT(NOELIG)
            END IF
            IF ( NEXTR1 .LT. 1  .OR.  NEXTR1 .GT. NPOINT ) THEN
               WRITE (IMPRIM,1040) NEXTR1,NPOINT
               WRITE (IMPRIM,1080)
               CALL LIBENT(NEXTR1)
            END IF
            IF ( NEXTR2 .LT. 1  .OR.  NEXTR2 .GT. NPOINT )THEN
               WRITE (IMPRIM,1040) NEXTR2,NPOINT
               WRITE (IMPRIM,1080)
               CALL LIBENT(NEXTR2)
            END IF
         END IF
C        --- CHARGER LES TABLEAUX DE TRAVAIL   ---
         M(IAL  ) = NOELIG
         M(IAL+1) = NEXTR1
         M(IAL+2) = NEXTR2
         M(IAL+3) = NOREFL
         M(IAL+4) = NFFRON
         XM(IAR) = RAISON
         IAL = IAL + 5
         IAR  = IAR + 1
         IAIN = IAPIN + ( J1 - 1 ) * LONLIG
         IF ( NFFRON .EQ. -1 ) THEN
C           --- POINTS INTERMEDIAIRES MANUELS   ---
            N2 = NOELIG - 2
            IF ( N2 .GT. 0 ) THEN
               IF ( DETAIL ) WRITE (IMPRIM,1020)
               M(IAIN) = N2
               IAIN = IAIN + 1
               DO 5 J2 = 1,N2
                  WRITE (IMPRIM,1090) J2
                  CALL LIBENT(NUME)
                  IER = 0
                  IF ( .NOT. ICONT ) GO TO 4
                  IF ( NUME .LT. 1  .OR.  NUME .GT. NPOINT ) IER = 1
                  IF ( IER .EQ. 0 ) GO TO 4
                  WRITE (IMPRIM,1045) NUME,NPOINT
                  WRITE (IMPRIM,1080)
                  CALL LIBENT(NUME)
    4             CONTINUE
C                 ---   CHARGER LE TABLEAU DE TRAVAIL   ---
                  M(IAIN) = NUME
                  IAIN = IAIN + 1
    5          CONTINUE
            ELSE
               M(IAIN) = 0
               IAIN = IAIN + 1
            END IF
         END IF
         IF ( NFFRON .EQ. - 3 ) THEN
C           --- POINT CENTRE DU CERCLE   ---
               IF ( DETAIL ) WRITE (IMPRIM,1021)
               WRITE (IMPRIM,2095)
               CALL LIBENT(NUME)
               IER = 0
               IF ( .NOT. ICONT ) GO TO 40
               IF ( NUME .LT. 1  .OR.  NUME .GT. NPOINT ) IER = 1
               IF ( IER .EQ. 0 ) GO TO 40
               WRITE (IMPRIM,1045) NUME,NPOINT
               WRITE (IMPRIM,1080)
               CALL LIBENT(NUME)
   40          CONTINUE
C              ---   CHARGER LE TABLEAU DE TRAVAIL   ---
               M(IAIN) = 1
               IAIN = IAIN + 1
               M(IAIN) = NUME
         END IF
    6 CONTINUE
C     ---   CONTROLES   ---
    7 IF (ILANG .EQ. 1) THEN
       CALL REPONT(ILANG,ITEST,' --  REMAIN IN THIS KEYWORD   ')
      ELSE
       CALL REPONT(ILANG,ITEST,' --  RESTER DANS CE MOT-CLE   ')
      END IF
      IF ( .NOT. ITEST ) GO TO 13
      WRITE (IMPRIM,2000)
      CALL LIBMAJ(TEXTE)
      IF ( TEXTE(1:1) .EQ. 'A' ) THEN
C        ---   ANNULER   ---
         CALL TUER('CNL1',M)
         CALL TUER('CNL2',M)
         CALL TUER('CNL3',M)
         RETURN
      ELSE IF ( TEXTE(1:1) .EQ. 'M' ) THEN
C        ---   MODIFIER   ---
         WRITE (IMPRIM,2010)
         CALL LIBENT(NUME)
         IF ( NUME .GT. NDLM ) THEN
            WRITE (IMPRIM,2020)
            GO TO 7
         END IF
         IA1 = IALIG
         IA2 = IARAI
         IF ( NUME .NE. 1 ) THEN
            DO 8 J=1,NUME-1
               IA1 = IA1 + 5
               IA2 = IA2 + 1
    8       CONTINUE
         END IF
         WRITE (IMPRIM,1015) NUME
         CALL LIBENT(NOELIG)
         M(IA1) = NOELIG
         CALL LIBENT(M(IA1+1))
         CALL LIBENT(M(IA1+2))
         CALL LIBENT(M(IA1+3))
         CALL LIBENT(NFFRON)
         M(IA1+4) = NFFRON
         CALL LIBRSP(XM(IA2))
         IA3 = IAPIN + ( NUME - 1 ) * LONLIG
         IF ( NFFRON .EQ. -1 ) THEN
            N2 = NOELIG - 2
            IF ( N2 .GT . 0 ) THEN
               M(IA3) = N2
               IA3 = IA3 + 1
               DO 9 J=1,N2
                  WRITE (IMPRIM,2030) J
                  CALL LIBENT(M(IA3))
                  IA3 = IA3 + 1
    9          CONTINUE
            END IF
         END IF
         IF ( NFFRON .EQ. -3 ) THEN
               WRITE (IMPRIM,2095)
               IA3 = IA3 + 1
               CALL LIBENT(M(IA3))
         END IF
         GO TO 7
      ELSE IF ( TEXTE(1:1) .EQ. 'I' ) THEN
C        ---   IMPRIMER   ---
         IA1 = IALIG
         IA2 = IARAI
         IMIN = 1
         IMAX = NDLM
         IF ( NDLM .GT. 15 ) THEN
            WRITE (IMPRIM,2040)
            CALL LIBENT(IMIN)
            CALL LIBENT(IMAX)
            IMIN = MAX (1,IMIN)
            IMIN = MIN (IMIN,NDLM)
            IMAX = MAX (IMAX,1)
            IMAX = MIN (IMAX,NDLM)
         END IF
         IF ( IMIN .NE. 1 ) THEN
            DO 10 J=1,IMIN-1
               IA1 = IA1 + 5
               IA2 = IA2 + 1
   10       CONTINUE
         END IF
         WRITE (IMPRIM,1050)
         DO 12 J=IMIN,IMAX
            WRITE (IMPRIM,2050) J,(M(IA1+I-1),I=1,5),XM(IA2)
            N2 = M(IA1+4)
            IA3 = IAPIN + (J - 1 ) * LONLIG
            IF ( N2 .EQ. -1 ) THEN
               N3 = M(IA3)
               IA3 = IA3 + 1
               DO 11 JJ=1,N3
                  WRITE (IMPRIM,2060) M(IA3+JJ-1)
   11          CONTINUE
              IA3 = IA3 + N3
            END IF
            IF ( N2 .EQ. -3 ) THEN
               IA3 = IA3 + 1
               WRITE (IMPRIM,2090) M(IA3)
            END IF
            IA1 = IA1 + 5
            IA2 = IA2 + 1
   12    CONTINUE
         GO TO 7
      ELSE
C        ---   ERREUR   ---
         GO TO 7
      END IF
C     ---   REPORTER   ---
   13 CONTINUE
      IA1 = IALIG
      IA2 = IARAI
      IBACK = 0
C
      DO 15 J=1,NDLM
         WRITE (NFDATA,2070) J,(M(IA1+I-1),I=1,5),XM(IA2)
         N2 = M(IA1+4)
         IA3 = IAPIN + ( J - 1 ) * LONLIG
         IF ( N2 .EQ. -1 ) THEN
            N3 = M(IA3)
            IA3 = IA3 + 1
            DO 14 JJ=1,N3
               WRITE (NFDATA,2080) M(IA3+JJ-1)
   14       CONTINUE
            IA3 = IA3 + N3
         END IF
         IF ( N2 .EQ. -3 ) THEN
            IA3 = IA3 + 1
            WRITE (NFDATA,2090) M(IA3)
         END IF
         IA1 = IA1 + 5
         IA2 = IA2 + 1
   15 CONTINUE
C
      CALL TUER('CNL1',M)
      CALL TUER('CNL2',M)
      CALL TUER('CNL3',M)
C
C1000 FORMAT(' PRINT PARAMETER                            (I) IMPRE'/   #GB
C    +       ' TOTAL NUMBER OF LINES IN THE MESH          (I) NDLM ')   #GB
C1010 FORMAT(' FOR EACH LINE WITH NUMBER ''NOLIG'' : '/                 #GB
C    +' THE NUMBER OF POINTS (INCLUDING EXTREMETIES)      (I)  NOELIG'/ #GB
C    +' NUMBER OF POINT EXTREMITY 1 ( FROM 1 TO NPOINT)   (I)  NEXTR1'/ #GB
C    +' NUMBER OF POINT EXTREMITY 2 ( FROM 1 TO NPOINT)   (I)  NEXTR2'/ #GB
C    +' REFERENCE NUMBER OF THE LINE                      (I)  NOREFL'/ #GB
C    +' OPTION FOR THE GEOMETRIC DESCRIPTION              (I)  NFFRON'/ #GB
C    +'  > 0 : DESCRIPTIVE FUNCTION ( S.P. FFRONT OR INTERPRETATION )'/ #GB
C    +'  = 0 : STRAIGHT LINE PASSING THROUGH THE EXTREMITIES'/          #GB
C    +'  =-1 : POINTS OF THE LINE ENTERED MANUALLY'/                    #GB
C    +'  =-2 : CIRCLE CENTRE AT THE ORIGIN'/                            #GB
C    +'  =-3 : CIRCLE WITH GIVEN CENTRE'/                               #GB
C    +' RATIO  ( 1. => POINTS EQUIDISTANT)               (R)  RAISON'/  #GB
C    +' ** IF NOELIG < 0 , SUPPRESS OF CONTROLES AND EXIT',             #GB
C    +'FROM ''LIGN''')                                                  #GB
C1011 FORMAT(' ** THE FUNCTION WITH INDEX ',I6,' DESCRIBES LINE ',I6)   #GB
C1015 FORMAT(' -- LINE NUMBER ',I6,' : NOELIG NEXTR1 NEXTR2 NOREFL ',   #GB
C    +       'NFFRON RAISON ?')                                         #GB
C1020 FORMAT(' FOR EACH INTERMEDIATE POINT :'/                          #GB
C    +' NUMBER OF THE POINT IN DIRECTION NEXTR1 TO NEXTR2 (I) NOEL')    #GB
C1021 FORMAT(' FOR THE CENTER OF CIRCLE :'/                             #GB
C    +' NUMBER OF THIS POINT                            (I) NOCE')      #GB
C1030 FORMAT(' %%   THE NUMBER OF POINTS ON LINE ',I3,' MUST BE > 1 ')  #GB
C1040 FORMAT(' %%  THE NUMBER OF EXTREMITIES ',I3,'MUST BE > 0 ET <=    #GB
C    + ',I3)                                                            #GB
C1045 FORMAT(' %%  THE POINT NUMBER',I3,' MUST BE > 0 OR <= ',I3)       #GB
C1050 FORMAT('$   NOLIG NOELIG NEXTR1 NEXTR2 NOREFL NFFRON       RAISON #GB
C    +$')                                                               #GB
C1060 FORMAT(' --  IMPRE NDLM ? ' )                                     #GB
C1070 FORMAT(2I6,T41,'$ IMPRE  NDLM   $')                               #GB
C1080 FORMAT(' --  %%  RE-ENTER THIS VALUE' )                           #GB
C1090 FORMAT( ' --  NOEL(',I3,') ?' )                                   #GB
C2000 FORMAT(' --  DELETE - MODIFY - PRINT ?' )                         #GB
C2010 FORMAT(' --  NUMBER OF THE LINE TO BE MODIFIED ?' )               #GB
C2020 FORMAT(' %% ERROR CNVAPL : NUME > NDLM     ' )                    #GB
C2030 FORMAT(' --  NOEL(',I3,') ?' )                                    #GB
C2040 FORMAT(' --  FIRST AND LAST LINES TO PRINT ?')                    #GB
C2050 FORMAT(2X,I6,5I7,5X,E12.6E2)                                      #GB
C2060 FORMAT(I6,T41,'$ NOEL')                                           #GB
C2070 FORMAT(2X,I6,5I7,5X,E12.6E2)                                      #GB
C2080 FORMAT(I6,T41,'$ NOEL')                                           #GB
C2090 FORMAT(I6,T41,'$ NOCE')                                           #GB
C2095 FORMAT(' --  NOCE ?')                                             #GB
C
 1000 FORMAT(' PARAMETRE D''IMPRESSION                      (I) IMPRE'/ #F
     +       ' NOMBRE DE LIGNES DU MAILLAGE                (I) NDLM ')  #F
 1010 FORMAT(' POUR CHAQUE LIGNE DE NUMERO ''NOLIG'' : '/               #F
     +' SON NOMBRE DE POINTS ( EXTREMITES COMPRISES )     (I)  NOELIG'/ #F
     +' NUMERO DU POINT EXTREMITE 1 ( DE 1 A NPOINT)      (I)  NEXTR1'/ #F
     +' NUMERO DU POINT EXTREMITE 2 ( DE 1 A NPOINT)      (I)  NEXTR2'/ #F
     +' NUMERO DE REFERENCE DE LA LIGNE                   (I)  NOREFL'/ #F
     +' OPTION POUR LA DESCRIPTION GEOMETRIQUE            (I)  NFFRON'/ #F
     +'  > 0 : FONCTION DESCRIPTIVE ( S.P. FFRONT OU INTERPRETEE)'/     #F
     +'  = 0 : DROITE PASSANT PAR LES EXTREMITES'/                      #F
     +'  =-1 : POINTS DE LA LIGNE RENTRES A LA MAIN'/                   #F
     +'  =-2 : CERCLE CENTRE A L''ORIGINE'/                             #F
     +'  =-3 : CERCLE DE CENTRE DONNE'/                                 #F
     +' RAISON  ( 1. => POINTS EQUIDISTANTS)              (R)  RAISON'/ #F
     +' ** SI NOELIG < 0 , SUPPRESSION DES CONTROLES ET SORTIE',        #F
     +' DE ''LIGN''')                                                   #F
 1011 FORMAT(' ** LA FONCTION D''INDICE ',I6,' DECRIRA LA LIGNE ',I6)   #F
 1015 FORMAT(' -- LIGNE NUMERO ',I6,' : NOELIG NEXTR1 NEXTR2 NOREFL ',  #F
     +       'NFFRON RAISON ?')                                         #F
 1020 FORMAT(' POUR CHAQUE POINT INTERMEDIAIRE :'/                      #F
     +' NUMERO DU POINT DANS LE SENS NEXTR1 VERS NEXTR2 (I) NOEL')      #F
 1021 FORMAT(' POUR LE CENTRE DU CERCLE :'/                             #F
     +' NUMERO DE CE POINT (CARACTERISTIQUE)            (I) NOCE')      #F
 1030 FORMAT(' %%  LE NOMBRE DE POINT PAR LIGNE ',I3,' DOIT ETRE > 1 ') #F
 1040 FORMAT(' %%  LE NUMERO D'' EXTREMITE ',I3,' DOIT ETRE > 0 ET <=   #F
     + ',I3)                                                            #F
 1045 FORMAT(' %%  LE NUMERO DU POINT',I3,' DOIT ETRE > 0 OU <= ',I3)   #F
 1050 FORMAT('$   NOLIG NOELIG NEXTR1 NEXTR2 NOREFL NFFRON       RAISON #F
     +$')                                                               #F
 1060 FORMAT(' --  IMPRE NDLM ? ' )                                     #F
 1070 FORMAT(2I6,T41,'$ IMPRE  NDLM   $')                               #F
 1080 FORMAT(' --  %%  REDONNER CETTE VALEUR' )                         #F
 1090 FORMAT( ' --  NOEL(',I3,') ?' )                                   #F
 2000 FORMAT(' --  ANNULER - MODIFIER - IMPRIMER ?' )                   #F
 2010 FORMAT(' --  NUMERO DE LA LIGNE A MODIFIER ?' )                   #F
 2020 FORMAT(' %% ERREUR CNVAPL : NUME > NDLM     ' )                   #F
 2030 FORMAT(' --  NOEL(',I3,') ?' )                                    #F
 2040 FORMAT(' --  PREMIERE ET DERNIERE LIGNES A IMPRIMER ?')           #F
 2050 FORMAT(2X,I6,5I7,5X,E12.6E2)                                      #F
 2060 FORMAT(I6,T41,'$ NOEL')                                           #F
 2070 FORMAT(2X,I6,5I7,5X,E12.6E2)                                      #F
 2080 FORMAT(I6,T41,'$ NOEL')                                           #F
 2090 FORMAT(I6,T41,'$ NOCE')                                           #F
 2095 FORMAT(' --  NOCE ?')                                             #F
C
      END
