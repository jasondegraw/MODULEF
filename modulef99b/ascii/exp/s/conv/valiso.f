      SUBROUTINE VALISO(OUINON,SPECTR,NEQUI,IEQUI,NOPTRA,VALEUR,VALIMP,
     +                  COLIMP,IMOD,NDT,NINCFV,TYPE)
C *********************************************************************
C    BUT : EXECUTER L'ACTION PREDISPOSER PAR OUINON
C   -----   MENU SPECIFIQUE AU ISOVALEUR
C       EN ENTREE / EN SORTIE:
C        ---------------------
C                     NDT = 100 *INCONNUE VARIATIONNELLE + MNEMONIQUE
C                     SPECTR : SPECTR DES ISOVALEURS
C                              S'IL EST <0 SPECTR INVERSE
C                     NOPTRA : ETAT DU PROBLEME
C                     IEQUI  : TYPE DE TRACER DES ISO
C                                1 ENTRE MIN ET MAX
C                                2 SUR DES VALEURS DONNEES
C                                3 LE MIN ET LE MAX SONT DONNEES
C                     NEQUI  : NOMBRE D'ISO
C                     VALEUR : TABLEAU DES ISO
C                     VALIMP :
C                              TABLEAU VALEURS-COULEURS
C                     COLIMP :
C                     IMOD   : PARAMETRE DE SORTIE
C                     NDT    : DEFINI LA FONCTION A VISUALISER
C                     NINCFV : NOMBRES D'INCONNUES VARIATIONNELLES
C                     TYPE IMPRESSION SELECTIF
C                     TYPE = 0 DANS TRSTRW
C                           = -1 DANS ISOPIW
C                     ISORT  : PARAMETRE DE SORTIE
C                       0 ON A PAS TRAITER D'ACTION
C                       1 UNE ACTION A ETE TRAITER
C ********************************************************************
C         PROGRAMMEUR B. MULLER DECEMBRE 87
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER  SPECTR,NDT,TYPE,NOPTRA(*),COLIMP(0:10)
      CHARACTER*37 IMPRES(11,2),MNEMON*4 ,REPON*4
      CHARACTER*4 OUINON,CHAR4,IREP*1
      LOGICAL ITEST,ISORT
      DIMENSION VALIMP(10),VALEUR(*)
 1070 FORMAT(1X,A,' : '/A/A)
 2010 FORMAT(1X,A/A/A/A/A/A)
 6001 FORMAT(A)
 6003 FORMAT(A21,A)
      IMPRIM = IINFO('I')
      ILANG = IINFO('LANGUE')
      IF ( OUINON(1:2) .EQ. '45' ) THEN
        IMPRES(1,1) = ' SPECTRES SUR MONITEUR 8 PLANS :     '
        IMPRES(1,2) = ' SPECTRUMS ON 8 PLAN MONITORS :      '
        IMPRES(2,1) = 'STANDARD  : ROUGE A BLEU          : 1'
        IMPRES(2,2) = 'STANDARD : RED TO BLUE            : 1'
        IMPRES(3,1) = 'ARC-EN-CIE: ROUGE A POURPRE       : 2'
        IMPRES(3,2) = 'RAINBOW  : RED TO MAGENTA         : 2'
        IMPRES(4,1) = 'THERMIQUE : NOI - ROU - JAU - BLA : 3'
        IMPRES(4,2) = 'THERMIC  : BLA - RED - YEL - WHI  : 3'
        IMPRES(5,1) = 'MAXIMUM   : NOI - COULEUR - BLA   : 4'
        IMPRES(5,2) = 'MAXIMUM  : BLA - RAINBOW - WHI    : 4'
        IMPRES(6,1) = 'NOIR ET BLANC                     : 5'
        IMPRES(6,2) = 'BLACK & WHITE                     : 5'
  200   WRITE (IMPRIM,2010)(IMPRES(I,ILANG+1),I=1,6)
        CALL LIBENT(SPECTR)
        IF ( SPECTR.GT.5 .OR. SPECTR.LT.1 ) THEN
          CALL BIP(1)
          GOTO 200
        ENDIF
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '46' ) THEN
        SPECTR = - SPECTR
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '25' ) THEN
        IMPRES(11,1) = ' NOMBRE D''ISOVALEURS              ? '
        IMPRES(11,2) = ' NUMBER OF ISOVALUES              ? '
        WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBENT( NEQUI )
        NEQUI = MIN ( NEQUI,200 )
        IF (IEQUI .EQ. 2) THEN
          NEQUI = MAX ( NEQUI,1 )
        ELSE
          NEQUI = MAX ( NEQUI,2)
        ENDIF
        GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '71' ) THEN
        IF ( NOPTRA(7) .EQ. 0 ) THEN
           NOPTRA(7) = 1
        ELSE
           NOPTRA(7) = 0
        END IF
        GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '72' ) THEN
  720   CONTINUE
        IMPRES(2,1) = 'CHOIX DE LA REPRESENTATION          '
        IMPRES(2,2) = 'CHOICE OF THE REPRESENTATION        '
        IMPRES(3,1) = ' -1 : TRAIT COULEUR FIXEE           '
        IMPRES(3,2) = ' -1 : DRAW FIXED COLOR              '
        IMPRES(4,1) = '  0 : TRAIT COULEUR                 '
        IMPRES(4,2) = '  0 : DRAW COLOR                    '
        IMPRES(5,1) = '  1 : REMPLISSAGE                   '
        IMPRES(5,2) = '  1 : FILLING                       '
        WRITE(IMPRIM,6001) (IMPRES(IND,ILANG+1) ,IND=2,5)
        CALL LIBENT(NOPTRA(8))
        IF (NOPTRA(8) .LT. -1 .OR. NOPTRA(8) .GT. 1) THEN
          IMPRES(2,1) = ' REPONSE INCORRECTE                 '
          IMPRES(2,2) = ' ANSWER WRONG                       '
          WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
          GOTO 720
        ENDIF
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '26' ) THEN
        IMPRES(2,1) = ' DE MIN A MAX : 1  --  DONNEES : 2  '
        IMPRES(2,2) = ' FROM MIN TO MAX : 1 --  GIVEN : 2  '
        IMPRES(3,1) = ' ENTRE 2 VALEURS : 3               ?'
        IMPRES(3,2) = ' BETWEEN 2 VALUES : 3              ?'
        IMPRES(1,1) = ' CHOIX DES COURBES                  '
        IMPRES(1,2) = ' CHOICE OF THE CURVES               '
        WRITE (IMPRIM,1070) (IMPRES(I,ILANG+1),I=1,3)
        CALL LIBENT( IEQUI )
        IEQUI = MIN ( IEQUI,3   )
        IEQUI = MAX ( IEQUI,1   )
        IF ( IEQUI .EQ. 2 ) THEN
          WRITE ( IMPRES(1,1) , '(A15,I6)' ) ' NOMBRES D''ISO ',NEQUI
          WRITE ( IMPRES(2,1) , '(A13,A22)') ' VOULEZ VOUS',
     +        'CHANGER (OUI-NON) ? '
          WRITE ( IMPRES(1,2) , '(A15,I6)' ) ' NUMBER OF ISO '
     +        ,NEQUI
          WRITE ( IMPRES(2,2) , '(A17,A15)') ' ARE YOU CHANGING',
     +        '  (YES - NO) ?  '
   56     WRITE (IMPRIM,6003) IMPRES(1,ILANG+1),IMPRES(2,ILANG+1)
          CALL LIBMAJ(REPON)
          CALL REPONS(REPON,ITEST,ISORT)
          IF (ISORT) GOTO 56
          IF (ITEST) THEN
             WRITE ( IMPRES(1,1) , '(A20)' ) ' NOMBRES D''ISO ? '
             WRITE ( IMPRES(1,2) , '(A20)' ) ' NUMBER OF ISO  '
             WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
             CALL LIBENT(NEQUI)
             NEQUI = MIN(NEQUI,200)
             NEQUI = MAX(NEQUI,1)
           ENDIF
            IF (NEQUI .EQ. 1) THEN
            WRITE ( IMPRES(1,1) , '(A20)' ) ' DONNEZ LA VALEUR '
            WRITE ( IMPRES(1,2) , '(A20)' ) ' GIVE THE VALUE '
           ELSE
          WRITE ( IMPRES(1,1) , '(A12,I6,A12)' ) ' DONNEZ LES ',NEQUI,
     +          ' VALEURS ? '
          WRITE ( IMPRES(1,2) , '(A12,I6,A12)' ) ' GIVE THE   ',NEQUI,
     +          ' VALUES  ? '
           ENDIF
           WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
           DO 51 J=1,NEQUI
              CALL LIBRSP (VAL1)
              DO 52 JJ = 1 , J-1
                IF (VAL1 .GT. VALEUR(JJ)) GOTO 52
                DO 53 JJJ = J , JJ+1,-1
   53             VALEUR(JJJ)=VALEUR(JJJ-1)
                VALEUR(JJ) = VAL1
                GOTO 51
   52         CONTINUE
              VALEUR(J) = VAL1
   51      CONTINUE
        ELSE IF ( IEQUI .EQ. 1 ) THEN
          NEQUI = MAX(NEQUI,2)
        ELSE IF ( IEQUI .EQ. 3 ) THEN
          NEQUI = MAX(NEQUI,2)
          NBRE = 2
          WRITE ( IMPRES(1,1) , '(A12,I6,A12)' ) ' DONNEZ LES ',NBRE,
     +          ' EXTREMA ? '
          WRITE ( IMPRES(1,2) , '(A12,I6,A12)' ) ' GIVE THE   ',NBRE,
     +          ' EXTREMA ? '
          WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
          CALL LIBRSP( VAL1 )
          CALL LIBRSP( VAL2 )
          VALEUR(1) = MIN ( VAL1,VAL2 )
          VALEUR(2) = MAX ( VAL1,VAL2 )
        END IF
        GO TO 5004
      ELSE IF ( OUINON(1:2) .EQ. '34' ) THEN
        IF ( SPECTR .EQ. 5 ) THEN
           IMPRES(11,1) = ' PAS D''ASSOCIATION POUR LE N. ET BL.'
           IMPRES(11,2) = ' NO ASSOCIATION FOR BLACK AND WHITE '
           WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
           GOTO 5004
        ENDIF
  399   I = 0
        SPECTR = 0
        IMPRES(11,1) = ' ASSOCIATION COULEUR-VALEUR MANUEL.:'
        IMPRES(11,2) = ' MANUAL COLOR-VALUE ASSOCIATION    :'
        WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
  400   IMPRES(11,1) = ' ASSOCIER UNE VALEUR AU NOIR (0/1) ?'
        IMPRES(11,2) = ' ASSOCIATE A VALUE TO BLACK ( 0/1 )?'
        WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(IREP)
        IF ( IREP.NE.'1' .AND. IREP.NE.'0'
     +      .AND. IREP.NE.'O' .AND. IREP.NE.'N' ) GOTO 400
        IF ( IREP .EQ. '1' .OR. IREP.EQ.'O' ) THEN
          I = I+1
          IMPRES(11,1) = ' VALEUR ASSOCIEE AU  NOIR :         '
          IMPRES(11,2) = ' VALUE ASSOCIATED TO THE BLACK :    '
          WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
          CALL LIBRSP( VALIMP(I) )
          COLIMP(I) = 1
        ENDIF
  401   IMPRES(11,1) = ' ASSOCIER UNE VALEUR AU MAGENTA    ?'
        IMPRES(11,2) = ' ASSOCIATE A VALUE TO MAGENTA      ?'
        WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(IREP)
        IF ( IREP.NE.'1' .AND. IREP.NE.'0'
     +      .AND. IREP.NE.'O' .AND. IREP.NE.'N' ) GOTO 401
        IF ( IREP .EQ. '1' .OR. IREP.EQ.'O' ) THEN
          I = I+1
          IMPRES(11,1) = ' VALEUR ASSOCIEE AU  MAGENTA :      '
          IMPRES(11,2) = ' VALUE ASSOCIATED TO MAGENTA  :     '
          WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
          CALL LIBRSP( VALIMP(I) )
          COLIMP(I) = 2
        ENDIF
  402   IMPRES(11,1) = ' ASSOCIER UNE VALEUR AU BLEU       ?'
        IMPRES(11,2) = ' ASSOCIATE A VALUE TO BLUE         ?'
        WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(IREP)
        IF ( IREP.NE.'1' .AND. IREP.NE.'0'
     +      .AND. IREP.NE.'O' .AND. IREP.NE.'N' ) GOTO 402
        IF ( IREP .EQ. '1' .OR. IREP.EQ.'O' ) THEN
          I = I+1
          IMPRES(11,1) = ' VALEUR ASSOCIEE AU  BLEU :         '
          IMPRES(11,2) = ' VALUE ASSOCIATED TO BLUE  :        '
          WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
          CALL LIBRSP( VALIMP(I) )
          COLIMP(I) = 3
        ENDIF
  403   IMPRES(11,1) = ' ASSOCIER UNE VALEUR AU CYAN       ?'
        IMPRES(11,2) = ' ASSOCIATE A VALUE TO CYAN         ?'
        WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(IREP)
        IF ( IREP.NE.'1' .AND. IREP.NE.'0'
     +      .AND. IREP.NE.'O' .AND. IREP.NE.'N' ) GOTO 403
        IF ( IREP .EQ. '1' .OR. IREP.EQ.'O' ) THEN
          I = I+1
          IMPRES(11,1) = ' VALEUR ASSOCIEE AU  CYAN :         '
          IMPRES(11,2) = ' VALUE ASSOCIATED TO CYAN  :        '
          WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
          CALL LIBRSP( VALIMP(I) )
          COLIMP(I) = 4
        ENDIF
  404   IMPRES(11,1) = ' ASSOCIER UNE VALEUR AU VERT       ?'
        IMPRES(11,2) = ' ASSOCIATE A VALUE TO GREEN        ?'
        WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(IREP)
        IF ( IREP.NE.'1' .AND. IREP.NE.'0'
     +      .AND. IREP.NE.'O' .AND. IREP.NE.'N' ) GOTO 404
        IF ( IREP .EQ. '1' .OR. IREP.EQ.'O' ) THEN
          I = I+1
          IMPRES(11,1) = ' VALEUR ASSOCIEE AU  VERT :         '
          IMPRES(11,2) = ' VALUE ASSOCIATED TO GREEN :        '
          WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
          CALL LIBRSP( VALIMP(I) )
          COLIMP(I) = 5
        ENDIF
  405   IMPRES(11,1) = ' ASSOCIER UNE VALEUR AU JAUNE      ?'
        IMPRES(11,2) = ' ASSOCIATE A VALUE TO YELLOW       ?'
        WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(IREP)
        IF ( IREP.NE.'1' .AND. IREP.NE.'0'
     +      .AND. IREP.NE.'O' .AND. IREP.NE.'N' ) GOTO 405
        IF ( IREP .EQ. '1' .OR. IREP.EQ.'O' ) THEN
          I = I+1
          IMPRES(11,1) = ' VALEUR ASSOCIEE AU  JAUNE  :       '
          IMPRES(11,2) = ' VALUE ASSOCIATED TO YELLOW  :      '
          WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
          CALL LIBRSP( VALIMP(I) )
          COLIMP(I) = 6
        ENDIF
  406   IMPRES(11,1) = ' ASSOCIER UNE VALEUR AU ROUGE      ?'
        IMPRES(11,2) = ' ASSOCIATE A VALUE TO RED          ?'
        WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(IREP)
        IF ( IREP.NE.'1' .AND. IREP.NE.'0'
     +      .AND. IREP.NE.'O' .AND. IREP.NE.'N' ) GOTO 406
        IF ( IREP .EQ. '1' .OR. IREP.EQ.'O' ) THEN
          I = I+1
          IMPRES(11,1) = ' VALEUR ASSOCIEE AU  ROUGE  :       '
          IMPRES(11,2) = ' VALUE ASSOCIATED TO RED  :         '
          WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
          CALL LIBRSP( VALIMP(I) )
          COLIMP(I) = 7
        ENDIF
  407   IMPRES(11,1) = ' ASSOCIER UNE VALEUR AU BLANC      ?'
        IMPRES(11,2) = ' ASSOCIATE A VALUE TO WHITE        ?'
        WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
        CALL LIBMAJ(IREP)
        IF ( IREP.NE.'1' .AND. IREP.NE.'0'
     +       .AND. IREP.NE.'O' .AND. IREP.NE.'N' ) GOTO 407
        IF ( IREP .EQ. '1' .OR. IREP.EQ.'O' ) THEN
          I = I+1
          IMPRES(11,1) = ' VALEUR ASSOCIEE AU  BLANC :        '
          IMPRES(11,2) = ' VALUE ASSOCIATED TO WHITE :        '
          WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
          CALL LIBRSP( VALIMP(I) )
          COLIMP(I) = 8
        ENDIF
        IF ( I .LT. 2 ) THEN
          CALL BIP(1)
          IMPRES(11,1) = ' NOMBRE INSUFFISANT DE COULEUR      '
          IMPRES(11,2) = ' INSUFFISANT NUMBER OF COLOR        '
          WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
          GOTO 399
        ENDIF
        COLIMP(0) = I
        GOTO 5004
      ELSE IF ( OUINON(1:2) .EQ. '32' ) THEN
CCCCCCC        IF (TYPE .NE. 0) THEN
        IF (TYPE .NE. -1) THEN
   32    IMPRES(11,1) = ' NUMERO DE L''INCONNUE CHOISIE    ?'
         IMPRES(11,2) = ' NUMBER OF THE CHOSEN UNKNOWN     ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBENT ( NDT1 )
         IF (NDT1  .LE. 0 .OR. NDT1 .GT. NINCFV) THEN
           CALL BIP(1)
           GOTO 32
         ENDIF
   43    IMPRES(11,1) = ' MNEMONIQUE CHOISIE OU ?          ? '
         IMPRES(11,2) = ' CHOSEN MNEMONIQUE  OR ?          ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBMAJ( MNEMON)
         IF (MNEMON .EQ. '?') THEN
           INTER = MNEMO(NDT2,MNEMON,-1)
           GOTO 43
         ENDIF
         INTER = MNEMO(NDT2,MNEMON,1)
         IF ( INTER .EQ. 0) THEN
          CALL BIP(1)
            GOTO 43
         ENDIF
         NDT = 100 * NDT1 + NDT2
         IMOD = 1
         GO TO 5004
        ELSE IF (TYPE .EQ. -1) THEN
         IMPRES(11,1) = ' NUMERO DU DEGRE DE LIBERTE CHOISI ?'
         IMPRES(11,2) = ' NUMBER OF THE CHOSEN D.O.F.      ? '
         WRITE (IMPRIM,6001) IMPRES(11,ILANG+1)
         CALL LIBENT ( NDT )
         IMOD = 1
         GO TO 5004
        ENDIF
      ENDIF
 5004 CONTINUE
      END
