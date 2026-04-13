      SUBROUTINE IMPGEN(IETAI,TAILLE,LUXE,NOPTRA,SHRINK,IELEG,ILIEU)
C *********************************************************************
C    BUT : IMPRESSION DU MENU GENERAL A LA PLUS PART DES PREPROCESSEURS
C   -----   VISUALISATIONS
C       EN ENTREE :
C        ----------   IETAI =  0 DESSIN AUTOMATIQUE
C                              1 DESSIN DE TAILLE TAILLE
C                     LUXE : CHOIX DES CARACTERES 0 : HARD
C                                                 1 : SOFT
C                     NOPTRA : ETAT DU PROBLEME
C                     SHRINK : COEFFICIENT DE SHRINK
C                     IELEG  : O PAS DE LEGENDE GENERAL
C                     ILIEU  : 0 APPEL PAR TRMACW
C                              1 ----------TRSTRW
C                              2 ----------ISOPIW
C ********************************************************************
C         PROGRAMMEUR B. MULLER DECEMBRE 87
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION NOPTRA(*)
      CHARACTER*37 IMPRES(11,2)
 6006 FORMAT(A,A/1X,78('-'))
 6007 FORMAT(A,G15.7/1X,78('-'))
      IMPRIM = IINFO('I')
      ILANG = IINFO('LANGUE')
      IMPRES(11,1) = ' | 31 | QUESTIONS SUR UNE S.D.    | '
      IMPRES(11,2) = ' | 31 | QUESTIONS ABOUT A D.S.    | '
      IMPRES(1,1)  = ' NON                                '
      IMPRES(1,2)  = ' NO                                 '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(1,ILANG+1)
      IMPRES(11,1) = ' | 30 | TAILLE DU DESSIN          | '
      IMPRES(11,2) = ' | 30 | PLOT SIZE                 | '
      IF ( IETAI .EQ. 0 ) THEN
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),'AUTO'
      ELSE
         WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),TAILLE
      END IF
      IMPRES(11,1) = ' | 40 | TYPE DES CARACTERES       | '
      IMPRES(11,2) = ' | 40 | CHARACTER TYPE            | '
      IF ( LUXE .EQ. 0 ) THEN
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),'HARD'
      ELSE
         WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),'SOFT'
      END IF
      IMPRES(11,1) = ' | 50 | ITEMS TRACES              | '
      IMPRES(11,2) = ' | 50 | ITEMS TO PLOT             | '
      IMPRES(1,1) = 'PAS DE MAILLAGE                     '
      IMPRES(1,2) = 'NOT MESH                            '
      IMPRES(2,1) = 'TRIANGULATION                       '
      IMPRES(2,2) = 'TRIANGULATION                       '
      IMPRES(3,1) = 'CONTOUR GEOMETRIQUE                 '
      IMPRES(3,2) = 'GEOMETRIC BOUNDARY                  '
      IMPRES(4,1) = 'FRONTIERE REFERENCEE                '
      IMPRES(4,2) = 'REFERENCED BOUNDARY                 '
      IMPRES(5,1) = 'MAILLAGE SHRINKE                    '
      IMPRES(5,2) = 'SHRINKED MESH                       '
      NOPTRA(1) = MIN( ABS(NOPTRA(1)), 4 )
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +             IMPRES(ABS(NOPTRA(1))+1,ILANG+1)
      IF ( NOPTRA(1) .EQ. 4 ) THEN
         IMPRES(11,1) = ' | 23 | COEFFICIENT DE SHRINK     | '
         IMPRES(11,2) = ' | 23 | SHRINK RATIO              | '
         WRITE (IMPRIM,6007) IMPRES(11,ILANG+1),SHRINK
      END IF
      IF ( NOPTRA(2).EQ.1 .AND. ILIEU .EQ. 0) THEN
           IMPRES(11,1) = ' | 50 | ITEMS TRACES ( DEFORMEE ) | '
           IMPRES(11,2) = ' | 50 | ITEMS TO PLOT (DEFORM)    | '
           NOPT = ABS(NOPTRA(7))
           WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),
     +                       IMPRES(ABS(NOPT)+1,ILANG + 1 )
      ENDIF
      IMPRES(11,1) = ' | 60 | LEGENDE                   | '
      IMPRES(11,2) = ' | 60 | LEGEND                    | '
      IMPRES(1,1) = 'NON                                 '
      IMPRES(1,2) = 'NO                                  '
      IMPRES(2,1) = 'OUI                                 '
      IMPRES(2,2) = 'YES                                 '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(IELEG+1,ILANG+1)
      IMPRES(1,1) = 'AUCUN                               '
      IMPRES(1,2) = 'NONE                                '
      IMPRES(2,1) = 'ELEMENTS                            '
      IMPRES(2,2) = 'ELEMENTS                            '
      IMPRES(3,1) = 'POINTS                              '
      IMPRES(3,2) = 'POINTS                              '
      IMPRES(4,1) = 'NOEUDS                              '
      IMPRES(4,2) = 'NODES                               '
      IMPRES(5,1) = 'SOUS-DOMAINES                       '
      IMPRES(5,2) = 'SUB-DOMAINS                         '
      IMPRES(6,1) = 'TOUTES REFERENCES                   '
      IMPRES(6,2) = 'ALL REFERENCES                      '
      IMPRES(7,1) = 'REFERENCE DES POINTS                '
      IMPRES(7,2) = 'REFERENCE OF POINTS                 '
      IMPRES(8,1) = 'REFERENCE DES NOEUDS                '
      IMPRES(8,2) = 'REFERENCE OF NODES                  '
      IMPRES(9,1) = 'REFERENCE DES ARETES                '
      IMPRES(9,2) = 'REFERENCE OF EDGES                  '
      IMPRES(10,1) = 'REFERENCE DES FACES                 '
      IMPRES(10,2) = 'REFERENCE OF FACES                  '
      IMPRES(11,1) = ' | 70 | NUMERO                    | '
      IMPRES(11,2) = ' | 70 | NUMBER                    | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(3)+1,ILANG+1)
      IMPRES(1,1) = 'CONTINU                             '
      IMPRES(1,2) = 'SOLID                               '
      IMPRES(2,1) = 'POINTILLE                           '
      IMPRES(2,2) = 'DOTTED                              '
      IMPRES(3,1) = 'TIRETE                              '
      IMPRES(3,2) = 'DASHED                              '
      IMPRES(4,1) = 'MIXTE                               '
      IMPRES(4,2) = 'MIXED                               '
      IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (MAILLAGE)| '
      IMPRES(11,2) = ' | 80 | LINE TYPE (MESH)          | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(5)+1,ILANG+1)
      IF (ILIEU .EQ. 0) THEN
C        TRMACW
        IF ( NOPTRA(2) .EQ. 1 ) THEN
            IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (DEFORMEE)| '
            IMPRES(11,2) = ' | 80 | LINE TYPE (DEFORMATION)   | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(6)+1,ILANG+1)
         END IF
         IF ( NOPTRA(2) .EQ. 2 ) THEN
            IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (ISOVAL.) | '
            IMPRES(11,2) = ' | 80 | LINE TYPE (ISOVALUES)     | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(6)+1,ILANG+1)
         END IF
         IF ( NOPTRA(2) .EQ. 3 ) THEN
            IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (FLECHES) | '
            IMPRES(11,2) = ' | 80 | LINE TYPE (ARRAYS)        | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(6)+1,ILANG+1)
         END IF
        ELSE IF (ILIEU .EQ. 1) THEN
C      TRSTRW
         IF (NOPTRA(2) .EQ. 1) THEN
           IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (CONTRAI.)| '
           IMPRES(11,2) = ' | 80 | LINE TYPE (STRESSES)      | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(6)+1,ILANG+1)
         ENDIF
      ELSE IF (ILIEU .EQ. 2) THEN
         IF ( NOPTRA(2) .GE. 1 ) THEN
            IMPRES(11,1) = ' | 80 | TYPE DES TRAITS (ISOVAL.) | '
            IMPRES(11,2) = ' | 80 | LINE TYPE (ISOVALUES)     | '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(NOPTRA(6)+1,ILANG+1)
         END IF
      END IF
      END
