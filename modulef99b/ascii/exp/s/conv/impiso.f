      SUBROUTINE IMPISO(NDT,SPECTR,NOPTRA,IEQUI,NEQUI,TYPE)
C *********************************************************************
C    BUT : IMPRESSION DU MENU SPECIFIQUE AU ISOVALEUR
C   -----
C       EN ENTREE :
C        ----------   NDT = 100 *INCONNUE VARIATIONNELLE + MNEMONIQUE
C                     SPECTR : SPECTR DES ISOVALEURS
C                              S'IL EST <0 SPECTR INVERSE
C                     NOPTRA : ETAT DU PROBLEME
C                     IEQUI  : TYPE DE TRACER DES ISO
C                                1 ENTRE MIN ET MAX
C                                2 SUR DES VALEURS DONNEES
C                                3 LE MIN ET LE MAX SONT DONNEES
C                     NEQUI  : NOMBRE D'ISO
C                     TYPE IMPRESSION SELECTIF
C                     TYPE = 0 DANS TRSTRW
C                            -1 DANS ISOPIW
C ********************************************************************
C         PROGRAMMEUR B. MULLER DECEMBRE 87
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION NOPTRA(*)
      INTEGER  SPECTR,NDT,TYPE
      CHARACTER*37 IMPRES(11,2),MNEMON*4
 6006 FORMAT(A,A/1X,78('-'))
 6009 FORMAT(A,I6/1X,78('-'))
        IMPRIM = IINFO('I')
        ILANG = IINFO('LANGUE')
        IF (TYPE .GT. 0) THEN
          IMPRES(11,1) = ' | 32 | INCONNUE CHOISIE          | '
          IMPRES(10,1) = ' | 32 | MNEMONIQUE CHOISI         | '
          IMPRES(11,2) = ' | 32 | UNKNOWN CHOSEN            | '
          IMPRES(11,2) = ' | 32 | MNEMONIC CHOSEN           | '  
          NDT1 = NDT /100
          NDT2 = NDT - 100*NDT1
          INTER = MNEMO(NDT2,MNEMON,0)
          WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),NDT1
          WRITE (IMPRIM,6006) IMPRES(10,ILANG+1),MNEMON
        ELSE IF (TYPE .EQ. -1) THEN
            IMPRES(11,1) = ' | 32 | DEGRE DE LIBERTE CHOISI   | '
            IMPRES(11,2) = ' | 32 | D.O.F. CHOSEN             | '
            WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),NDT
        ENDIF
        IMPRES(11,1) = ' | 25 | NOMBRE D''ISOVALEURS       | '
        IMPRES(11,2) = ' | 25 | NUMBER OF ISOVALUES       | '
        WRITE (IMPRIM,6009) IMPRES(11,ILANG+1),NEQUI
        IMPRES(11,1) = ' | 26 | CHOIX DES ISOVALEURS      | '
        IMPRES(11,2) = ' | 26 | ISOVALUE CHOICE           | '
        IMPRES(1,1) = ' MIN < ** < MAX             '
        IMPRES(1,2) = ' MIN < ** < MAX             '
        IMPRES(2,1) = ' DE VALEURS DONNEES         '
        IMPRES(2,2) = ' OF GIVEN VALUES            '
        IMPRES(3,1) = ' ENTRE 2 VALEURS            '
        IMPRES(3,2) = ' BETWEEN 2 VALUES           '
        WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IEQUI,ILANG+1)
        IMPRES(11,1) = ' | 72 | DESSIN DES ISOVALEURS     | '
        IMPRES(11,2) = ' | 72 | ISOVALUES PLOT            | '
        IMPRES(1,1) = ' AU TRAIT (COULEUR FIXE)        '
        IMPRES(1,2) = ' LINE (FIXED COLOUR)            '
        IMPRES(2,1) = ' AU TRAIT COULEUR               '
        IMPRES(2,2) = ' COLOUR LINE                    '
        IMPRES(3,1) = ' REMPLISSAGE                '
        IMPRES(3,2) = ' COLOURED-IN                '
        WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +        IMPRES(NOPTRA(8)+2,ILANG+1)
        IMPRES(11,1) = ' | 45 | SPECTRE DE COULEURS       | '
        IMPRES(11,2) = ' | 45 | COLOR SPECTRUM            | '
        IMPRES(1,1)  = ' CREATION                   '
        IMPRES(1,2)  = ' CREATION                   '
        IMPRES(2,1)  = ' STANDARD : ROUGE -> BLEU       '
        IMPRES(2,2)  = ' STANDARD : RED -> BLUE         '
        IMPRES(3,1)  = ' ARC EN CIEL : ROUGE -> VIOLET      '
        IMPRES(3,2)  = ' RAINBOW : RED -> VIOLET        '
        IMPRES(4,1)  = ' THERMIQUE                  '
        IMPRES(4,2)  = ' THERMAL                    '
        IMPRES(5,1)  = ' MAXIMUM : NOIR -> BLANC        '
        IMPRES(5,2)  = ' MAXIMUM : BLACK -> WHITE       '
        IMPRES(6,1)  = ' NOIR ET BLANC              '
        IMPRES(6,2)  = ' BLACK & WHITE              '
        I = ABS( SPECTR )+1
        WRITE (IMPRIM,6006 ) IMPRES(11,ILANG+1),IMPRES(I,ILANG+1)
        IMPRES(11,1) = ' | 46 | SENS DU SPECTRE           | '
        IMPRES(11,2) = ' | 46 | SPECTRUM DIRECTION        | '
        IMPRES(1,1)  = ' DIRECTE                    '
        IMPRES(1,2)  = ' DIRECT                     '
        IMPRES(2,1)  = ' INVERSE                    '
        IMPRES(2,2)  = ' INVERSE                    '
        IF ( SPECTR .GT. 0 ) THEN
           I = 1
        ELSE
           I = 2
        ENDIF
        WRITE (IMPRIM,6006 ) IMPRES(11,ILANG+1),IMPRES(I,ILANG+1)
        IMPRES(11,1) = ' | 34 | COULEUR-VALEUR IMPOSE     | '
        IMPRES(11,2) = ' | 34 | COLOR-VALUE IMPOSED       | '
        IMPRES(1,1)  = ' NON                    '
        IMPRES(1,2)  = ' NO                     '
        IMPRES(2,1)  = ' OUI                    '
        IMPRES(2,2)  = ' YES                    '
        IF ( SPECTR .EQ. 0 ) THEN
           I = 2
        ELSE
           I = 1
        ENDIF
        WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(I,ILANG+1)
        IMPRES(11,1) = ' | 71 | MARQUAGE DES ISOVALEURS   | '
        IMPRES(11,2) = ' | 71 | ISOVALUES ARE POINTED     | '
        IMPRES(1,1)  = ' NON                    '
        IMPRES(1,2)  = ' NO                     '
        IMPRES(2,1)  = ' OUI                    '
        IMPRES(2,2)  = ' YES                    '
        WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +              IMPRES(NOPTRA(7)+1,ILANG+1)
        END
