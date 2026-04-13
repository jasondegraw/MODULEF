      SUBROUTINE CALVAL (ITEMP, CVAL , IARE , APPL , M , NSOM2D
     +                   ,NFB)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     CALCUL DE LA VALEUR DE L'INC. VARIATIONNELLE DANS LE
C ---       MAILLAGE 2D AU ITEMP-IEME PAS DE TEMPS
C ......................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 6 DECEMBRE 1985
C ......................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  ITEMP  : NUMERO DU PAS DE TEMPS
C  IARE   : TABLEAU 2*NSOM2D DECRIVANT LES EXTREMES DE L'ARETE SUR
C           LAQUELLE SE TROUVE UN NOEUD DU MAILLAGE 2D
C  APPL   : TABLEAU DES MESURES ALGEBRIQUES A CHAQUE NOEUD
C  NSOM2D : NOMBRE DE SOMMETS DU MAILLAGE 2D
C  M      : SUPER TABLEAU MODULEF
C  NFB    : UNITE LOGIQUE SERVANT POUR LES ENTREES/SORTIES DE LA SD B
C SORTIE
C  CVAL   : TABLEAU DES VALEURS AUX NOEUDS DU MAILLAGE 2D
C ....................................................................
      DIMENSION CVAL(*)
      DIMENSION M(*)
      DIMENSION IARE(2,*)
      DIMENSION APPL(*)
C COMMON DE LA STRUCTURE DE DONNEES B
      COMMON/ALB/NEB,NB0,IAB0,LB0,
     +NB1,IAB1,LB1,NB2,IAB2,LB2,NB3,IAB3,LB3,NB4,IAB4,LB4
C
C UTILISATION DU COMMON COMCHA AFIN DE RECUPERER LE NUMERO DU D.L A
C       VISUALISER : NDT
C
      COMMON/ COMCHA /IELEM,LINDIC,IEQU1,NEQU1,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMI1,VALMA1,SHRINK,RAPORT,FLECHE,VMI1,VMA1
   90 FORMAT (' %% ERREUR CALVAL : LE NOMBRE DE DEGRES DE LIBERTES EST'
     +        ,'NON CONSTANT CAS NON PREVUE! STOP.')
  100 FORMAT (' %% ERREUR CALVAL : LE CODE DE STOCKAGE DU TABLEAU B4 ',
     +        '(NCODSB) = ',I6,' VALEUR NON PREVUE! STOP.')
C 1- INITIALISATION DES VARIABLES
C     1-1 INITIALISATION DES VARIABLES DANS LA SD B
C                             NOMBRE DE TABLEAUX B4
C      NBRTB4 = M( IAB2 + 7 )   OPTIMISEUR
C                             NOMBRE DE TABLEAUX B4
      NBLOC  = M( IAB2 + 5 )
C                             NOMBRE DE NOEUD + 1
      NOE1  = M( IAB2+6) + 1
C                             ND =
      ND    = M( IAB2+8 )
C                             VALEUR MAXI DE L'INDICE 1 DE B4
      NDSM  = M( IAB2+2 )
C                             LONGUEUR D'UN BLOC
C      M2    = M( IAB2+3 )   OPTIMISEUR
C                             TYPE DU TABLEAU B4
      NTYB  = M( IAB2   )
C
      NCODSB  = M(IAB2 + 10)
      IF(ND .GT. 0) THEN
          NTDL = LRNDL1(NOE1,M,ND,NOE1,I)
      ELSE
         IMPRIM = IINFO('I')
          WRITE(IMPRIM,90)
           CALL ARRET(90)
      ENDIF
C     1-2 INITIALISATION DU TABLEAU CVAL
      DO 1 I = 1 , NSOM2D
         CVAL( I ) = 0.
    1 CONTINUE
C 2- RECHERCHE DE LA VALEUR DU DL 1 AU NOEUD INOEUD
      IF ( NFB .LT. 0 ) THEN
C     2-1 CAS D'UN FICHIER EN ACCES DIRECT
C        ( POSITION DU POINTEUR AU BON ENREGISTREMENT )
         IN0 = NEB + NBLOC * (ITEMP -1)
C        2-1-1 INITIALISATION DES VARIABLES DE DEPLACEMENT DANS B4
         J1    = 1
C         NO    = 1  OPTIMISEUR
C        2-1-2 LECTURE DU FICHIER BLOC PAR BLOC
         DO 11 IB = 1 , NBLOC
C        2-1-3 LECTURE DU ITAB-IEME TABLEAU B4
           IN1 = IB + IN0
           CALL LEPDIR( NFB , IN1 , M(IAB4) , LB4 )
           IF ( NCODSB .EQ. -1 ) THEN
C
C              J2 EST LE NUMERO DU DERNIER NOEUD DU IB BLOC
C
               J2 = M( IAB3 + IB ) / ND
            ELSE IF ( NCODSB .EQ. -2) THEN
C
C              J2 EST LE NUMERO DU DERNIER NOEUD DU IB BLOC
C
               J2 = M( IAB3 + IB)
            ELSE
               IMPRIM = IINFO('I')
               WRITE(IMPRIM,100) NCODSB
               CALL ARRET(100)
            ENDIF
C        2-1-4 PARCOURS DANS UN BLOC
            DO 12 J = J1 , J2
              INDICE = NDL(J) + NDT
              DO 13 I = 1  , NSOM2D
                 IF ( J .EQ. IARE( 1 , I ) ) THEN
                   AMULT = ABS( APPL( IARE( 2 , I ) ) )
                   CVAL ( I ) = CVAL( I ) + AMULT *
     +                          ANALB4 ( NDSMT , INDICE , NDSM , NTYB ,
     +                          M(IAB4),M(IAB4),M(IAB4),M(IAB4),M(IAB4))
                 ELSE
                   IF ( J .EQ. IARE( 2 , I ) ) THEN
                     IF( IARE( 1 , I ) .EQ. 0 ) THEN
                        AMULT = 1.
                     ELSE
                        AMULT = ABS( APPL( IARE( 1 , I ) ) )
                     END IF
                     CVAL ( I ) = CVAL( I ) + AMULT *
     +                          ANALB4 ( NDSMT , INDICE , NDSM , NTYB ,
     +                          M(IAB4),M(IAB4),M(IAB4),M(IAB4),M(IAB4))
                   END IF
                 END IF
   13         CONTINUE
   12       CONTINUE
            J1 = J2 + 1
   11    CONTINUE
      ELSE
C     2-2 CAS D'UN FICHIER SEQUENTIEL
C          LECTURE TABLEAU B4 PAR TABLEAU B4, EN TENANT COMPTE DE LA
C          PRESENCE DE PLUSIEURS BLOC, JUSQU'AU TEMPS ITEMP
         DO 21 ITAB = 1 , (ITEMP-1)* NBLOC
C        2-2-1 LECTURE DU ITAB-IEME TABLEAU B4
            READ (NFB)  LE ,(M( IAB4 + IND ) ,IND = 0,LE-1)
   21    CONTINUE
C        2-2-2 INITIALISATION DES VARIABLES DE DEPLACEMENT DANS B4
         J1    = 1
C         NO    = 1    OPTIMISEUR
C        2-2-3 LECTURE DU FICHIER BLOC PAR BLOC
         DO 22 IB = 1 , NBLOC
            READ (NFB)  LE ,(M( IAB4 + IND ) ,IND = 0,LE-1)
            IF ( NCODSB .EQ. -1 ) THEN
C
C              J2 EST LE NUMERO DU DERNIER NOEUD DU IB BLOC
C
               J2 = M( IAB3 + IB ) / ND
            ELSE IF ( NCODSB .EQ. -2) THEN
C
C              J2 EST LE NUMERO DU DERNIER NOEUD DU IB BLOC
C
               J2 = M( IAB3 + IB)
            ELSE
               IMPRIM = IINFO('I')
               WRITE(IMPRIM,100) NCODSB
               CALL ARRET(100)
            ENDIF
C        2-2-4 PARCOURS DANS UN BLOC
            DO 23 J = J1 , J2
               INDICE = NDL(J) + NDT
               DO 24 I = 1  , NSOM2D
                 IF ( J .EQ. IARE( 1 , I ) ) THEN
                   AMULT = ABS( APPL( IARE( 2 , I ) ) )
                   CVAL ( I ) = CVAL( I ) + AMULT *
     +                          ANALB4 ( NDSMT , INDICE , NDSM , NTYB ,
     +                          M(IAB4),M(IAB4),M(IAB4),M(IAB4),M(IAB4))
                 ELSE
                   IF ( J .EQ. IARE( 2 , I ) ) THEN
                     IF( IARE( 1 , I ) .EQ. 0 ) THEN
                        AMULT = 1.
                     ELSE
                        AMULT = ABS( APPL( IARE( 1 , I ) ) )
                     END IF
                     CVAL ( I ) = CVAL( I ) + AMULT *
     +                            ANALB4 ( NDSMT ,INDICE, NDSM , NTYB ,
     +                          M(IAB4),M(IAB4),M(IAB4),M(IAB4),M(IAB4))
                   END IF
                 END IF
   24          CONTINUE
   23       CONTINUE
            J1 = J2 + 1
   22    CONTINUE
      END IF
C 3- FIN DE CALCUL DE CVAL
      DO 2 I = 1 , NSOM2D
         IF ( IARE( 1 , I ) .NE. 0 ) THEN
            ADIV = ABS( APPL(IARE( 1,I ))) +  ABS( APPL(IARE( 2,I )))
            CVAL( I ) = CVAL(I) / ADIV
         END IF
    2 CONTINUE
      END
