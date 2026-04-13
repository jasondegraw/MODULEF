      SUBROUTINE CEFPLN ( IA , M , NCOPNP , NE2D , IA2D ,NSOM2D , NTYP
     +           , APPL , AREP , BREP ,PTM , NAREF , IAT , IFAC , NOFAC
     +           , CSEF , CNOD , IARE , IFAU )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     CREATION D'UN EF 2D A PARTIR DE LA TRACE D'UN EF
C ---       SUR UN PLAN
C ......................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 6 DECEMBRE 1985
C ......................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  IA     : ADRESSE DE L'EF 3D TRAITE DANS M
C  M      : SUPER-TABLEAU DE STOCKAGE DES SD
C  NCOPNP : INDICATEUR DU TABLEAU DES EF:PTS ET NOEUDS CONFONDUS OU NON
C  NE2D   : NOMBRE D'ELEMENTS DU MAILLAGE 2D
C  IA2D   : ADRESSE COURANTE DU TABLEAU DECRIVANT LE MAILLAGE 2D
C  NSOM2D : NOMBRE DE SOMMETS DU MAILLAGE 2D
C  NTYP   : TYPE DU TABLEAUX DES COORDONNES DU MAILLAGE 3D
C  APPL   : TABLEAU DES MESURES ALGEBRIQUES A CHAQUE NOEUD
C  AREP   : MATRICE DE CHANGEMENT DE REPERE (ESPACE 3D AU 'REPERE PLAN')
C  BREP   : CHANGEMENT D'ORIGINE  (ESPACE 3D AU 'REPERE PLAN')
C  PTM    : PLAN D'EQUATION  PTM(1)*X+PTM(2)*Y+PTM(3)*Z+PTM(4)=0.
C  NAREF  : NOMBRE D'ARETES DE L'EF
C  IAT    : DESCRIPTEUR ARETES-SOMMETS
C  IFAC   : DESCRIPTEUR ARETES-FACES
C  NOFAC  : DESCRIPTEUR NOEUDS-FACES
C  CSEF   : DESCRIPTION DES E.F. (MEME FORMAT QUE NOP5)
C  CNOD   : COORDONNEES DES SOMMETS DU MAILLAGE 2D
C  IARE   : TABLEAU LIANT LES NOEUDS 2D AUX SOMMETS D'UNE ARETE 3D
C  IFAU   : TABLEAU ASSOCIANT UN EF 3D A SA TRACE DANS LE PLAN (ADRESSE
C           DANS LE TABLEAU NOP5 )
C ....................................................................
C COMMON DE LA STRUCTURE DE DONNEES NOPO
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      DIMENSION  APPL(*)
      DIMENSION  CNOD(2,*)
      INTEGER    CSEF(*)
      INTEGER    IFAU(*)
      DIMENSION  IARE(2,*)
C                            SUPER TABLEAU
      DIMENSION M(*)
C                            EQUATION DU PLAN
      DIMENSION PTM(4)
C                            MATRICES DE CHANGEMENT DE REPERE
      DIMENSION AREP(3,3)
      DIMENSION BREP(3)
C                        DESCRIPTION ARETES-SOMMETS
      DIMENSION IAT(2,*)
C                        DESCRIPTION ARETE-FACES
      DIMENSION IFAC(2,*)
C                        DESCRIPTION NOEUD-FACES
      DIMENSION NOFAC(3,*)
C                        DESCRIPTEUR DES INTERSECTIONS EF PLAN
      DIMENSION ICOUPE(10)
      DIMENSION INOEUD(16)
C  1- INITIALISATION
C                    TYPE DE L'ELEMENT GENERATEUR DE LA TRACE
      NCGE = M( IA + 1 )
C                    NOMBRE DE MOTS A SUIVRE
      NMAE = M( IA + 2 )
C                    NUMERO DU SOUS-DOMAINE
      NSD  = M( IA + 3 )
C                    NOMBRE DE NOEUDS DE L'EF
      NNO  = M( IA + 4 )
C  2- RECHERCHE DE L'INTERSECTION ENTRE L'EF ET LE PLAN
C      2-1 BOUCLE SUR CHAQUE ARETE DE L'EF
      IA1 = IA + 4
      INC = 0
      IFLAG = 0
      DO 1 I = 1 , NAREF
C                        I1 ET I2 NUMERO DES NOEUDS EXTR. DE L'AR.
         I1 = M( IA1 + IAT( 1 , I ) )
         I2 = M( IA1 + IAT( 2 , I ) )
C                        SI ATEST < OU = 0. ALORS  L'ARETE COUPE LE PLAN
         ATEST = APPL( I1 ) * APPL( I2 )
         IF ( ATEST .LE. 0. ) THEN
            IF ( ATEST .EQ. 0. ) THEN
C                        AU MOINS UN NOEUD DU MAILL. 3D DANS LE PLAN
              IFLAG = IFLAG + 1
              IF ( APPL( I1 ) .EQ. 0. ) THEN
C                        LE NOEUD I1 EST DANS LE PLAN
                  INOEUD( IFLAG ) = IAT( 1 , I )
                  IF ( APPL( I2 ) .EQ. 0. ) THEN
C                        LES 2 NOEUDS SONT DANS LE PLAN
                     IFLAG = IFLAG + 1
                     INOEUD( IFLAG ) = IAT( 2 , I )
                  END IF
              ELSE
C                        SEUL LE NOEUD I2 EST DANS LE PLAN
                  INOEUD( IFLAG ) = IAT( 2 , I )
              END IF
            ELSE
               INC =  INC + 1
               ICOUPE( INC ) = I
            END IF
         END IF
    1 CONTINUE
C      2-2 TRAITEMENT DU CAS OU AU MOINS UN NOEUD 3D EST DANS LE PLAN
      IF ( IFLAG .GT. 0 ) THEN
C          RECHERCHE DES NOEUDS (3D) REPETES PLUSIEURS FOIS
        DO 2 I = 1 , IFLAG
           ICN = INOEUD( I )
           IF ( ICN .NE. 0 ) THEN
              DO 3 J = I+1 , IFLAG
                  IF ( ICN .EQ. INOEUD( J ) ) INOEUD ( J ) = 0
    3         CONTINUE
           END IF
    2   CONTINUE
C          RECHERCHE DU NOMBRE DE NOEUDS (3D) DANS LE PLAN
        ITEST = 0
        DO 4 I = 1 , IFLAG
           IF ( INOEUD( I ) .NE. 0 ) THEN
              INC = INC + 1
              ITEST = ITEST + 1
              ICOUPE( INC ) = - INOEUD(I)
           END IF
    4   CONTINUE
      END IF
C      2-3 BOUCLE SUR CHAQUE FACE DE L'EF DANS LE CAS OU L'INTERSECTION
C          DU PLAN AVEC L'ELEMENT FINI EST NON VIDE
C           (RAJOUT D'UN NOUVEL ELEMENT FINI AU MAILLAGE 2D)
      IF ( INC .GT. 2 ) THEN
C         2-3-1 INITIALISATION POUR UN NOUVEL ELEMENT
C NUMERO DE L'EF
         NE2D = NE2D + 1
C IFAU PERMET DE MEMORISER L'EF D'ORIGINE
C      (AMELIORATION DE L'INTERPOLATION)
         IFAU ( NE2D ) = IA
C                    STOCKAGE DU TYPE DE L'EF GENERATEUR
         CSEF( IA2D + 1 ) = NCGE
C                    NOMBRE DE MOTS A SUIVRE
         CSEF( IA2D + 2 ) = 0
         INING = 0
         IF( NMAE .NE. 0 ) THEN
            IPOS = IA + 5 + NNO
            IF(NCOPNP.EQ.0) THEN
               NPO = M( IPOS )
               IPOS = IPOS + 1 + NPO
            END IF
            INING = M( IPOS )
            IF ( INING .EQ. 1 ) THEN
               CSEF( IA2D + 2 ) = 2 * INC + 1
C VARIABLE INING DU CAS 2D
               IP2D  = IA2D + INC + 5
               CSEF( IP2D ) = 2
C NOMBRE DE FACE DE L'EF 3D
               NFAC3D = NBFACE(NCGE)
            ELSE
               INING = 0
            END IF
         END IF
C                    NUMERO DU SOUS-DOMAINE
         CSEF( IA2D + 3 ) = NSD
C                    NOMBRE DE NOEUDS DE L'EF
         CSEF( IA2D + 4 ) = INC
         IA2D1 = IA2D + 4
         ITEST1 = 0
         GOTO 40
   41    CONTINUE
C        SORTIE FORCE DE LA BRANCHE THEN DU IF POUR RENTRER DANS
C        LA BRANCHE ELSE
         ITEST1 = 1
   40    CONTINUE
         IF ( INC .EQ. ITEST .AND. ITEST1 .EQ. 0) THEN
C         2-3-2 CAS OU LA TRACE DE L'EF 3D DANS LE PLAN
C               EST L'UNE DE CES FACES
C RECUPERATION DES 3 PREMIERS SOMMETS DE LA FACE
            IAR1  = -ICOUPE(1)
            IAR2  = -ICOUPE(2)
            IAR3  = -ICOUPE(3)
            NSOM2S = NSOM2D
C RECHERCHE DE LA FACE COMMUNE IFC A CES INC PTS
            DO 20 I = 1 , 3
              IFC = NOFAC( I , IAR1 )
              DO 21 J = 1 , 3
                IF ( IFC .EQ. NOFAC (J,IAR2)) THEN
                   IF ( IFC .EQ. NOFAC (1,IAR3)
     +             .OR. IFC .EQ. NOFAC (2,IAR3)
     +             .OR. IFC .EQ. NOFAC (3,IAR3) ) GOTO 22
                END IF
   21         CONTINUE
   20       CONTINUE
C CAS D'UNE SECTION DIAGONALE 3D PASSANT PAR DES SOMMETS DU MAILL. 3D
      GOTO 41
   22       CONTINUE
C CAS POINTS = NOEUD DU MAILLAGE 3D
         I  = 1
         I1 = 1
   23    CONTINUE
            IA2D1 = IA2D1 + 1
C NUMERO DU NOEUD COURANT SUR L'EF 3D
            IAR = -ICOUPE( I1 )
            ICOUPE( I1 ) = 0
            NSOM1 = M( IA1  + IAR )
            CALL PTMAIL ( NSOM1 , 0 , PTM , M(IANOP4) , NTYP ,
     +                     IARE , CNOD , AREP , BREP , NSOM2D , NRES2D )
            CSEF( IA2D1 ) = NRES2D
C
            IF1 = NOFAC( 1 , IAR )
            IF ( IF1 .NE. IFC ) THEN
               IF2 = NOFAC( 2 , IAR )
               IF ( IF2 .EQ. IFC ) IF2 = NOFAC( 3 , IAR )
            ELSE
               IF1 = NOFAC( 2 , IAR )
               IF2 = NOFAC( 3 , IAR )
            END IF
C
            DO 24 J = 1 , INC
              IAR1 = -ICOUPE(J)
              IF( IAR1 .NE. 0 ) THEN
C IF1 CONTIENT LE NOEUD IAR1 DE L'EF ET L'ARETE
                 IF ( IF1 .EQ. NOFAC (1,IAR1)
     +           .OR. IF1 .EQ. NOFAC (2,IAR1)
     +           .OR. IF1 .EQ. NOFAC (3,IAR1) ) GOTO 25
C IF2 CONTIENT LE NOEUD IAR1 DE L'EF ET L'ARETE
                 IF ( IF2 .EQ. NOFAC (1,IAR1)
     +           .OR. IF2 .EQ. NOFAC (2,IAR1)
     +           .OR. IF2 .EQ. NOFAC (3,IAR1) ) GOTO 25
              END IF
   24       CONTINUE
   25       CONTINUE
C TRAITEMENT DU CAS OU L'ELEMENT CREE EST SUR UNE LIMITE REFERENCEE
               IF( INING .EQ. 1 ) THEN
C ARETE A LE MEME NUMERO DE FRONTIERE QUE LA FACE
                 CSEF( IP2D + I ) = M( IPOS + IFC )
C NOEUD A LE MEME NUMERO QUE LE NOEUD 3D EQUIVALENT
                 CSEF( IP2D + INC + I ) = M( IPOS + NFAC3D + NAREF+ IAR)
               END IF
           I1 = J
           I = I + 1
           IF( I .LE. INC ) GOTO 23
C   VERIFICATION QUE L'ELEMENT 2D CREE N'EST PAS DEJA DANS LE TABLEAU
           IF( NSOM2S .EQ. NSOM2D ) THEN
C CAS L'ELEMENT PEUT DEJA EXISTER
             ITEST = 0
           ELSE
C ELEMENT NOUVEAU ( CAR CREATION D'AU MOINS UN NOUVEAU SOMMET)
             ITEST = 1
           END IF
           CALL F3D2D( ITEST , NE2D, CSEF, CSEF(IA2D+1) )
         ELSE
C         2-3-3 CALCUL DU POLYGONE CONVEXE TRACE DE L'EF 3D DANS LE PLAN
C               ( L'ELEMENT 2D N'EST PAS UNE FACE DE L'ELEMENT 3D )
C MEMORISATION DES FACES LIEES AU SOMMET 1 DE L'ELEMENT 2D
         IAR = ICOUPE( 1 )
         IF ( IAR .GT. 0 ) THEN
             IFP1 = IFAC( 1 , IAR )
             IFP2 = IFAC( 2 , IAR )
             IFP3 = 0
         ELSE
             IAR = -IAR
             IFP1 = NOFAC( 1 , IAR )
             IFP2 = NOFAC( 2 , IAR )
             IFP3 = NOFAC( 3 , IAR )
         END IF
         I  = 1
         I1 = 1
    5    CONTINUE
C
            IA2D1 = IA2D1 + 1
C NUMERO DE L'ARETE OU L'INTERSECTION A LIEU
            IAR = ICOUPE( I1 )
            ICOUPE( I1 ) = 0
C STOCKAGE DES NOEUDS DE L'ARETE GENERATRICE DE LA COUPE DANS LA NOPO 3D
            IF ( IAR .GT. 0 ) THEN
C CAS POINTS SUR UNE ARETE
C  CREATION D'UN NOEUD 2D DANS CNOD SI NECESSAIRE
             NSOM1 = M( IA1 + IAT( 1 , IAR ) )
             NSOM2 = M( IA1 + IAT( 2 , IAR ) )
             CALL PTMAIL ( NSOM1 , NSOM2 , PTM , M(IANOP4) , NTYP ,
     +                     IARE , CNOD , AREP , BREP , NSOM2D , NRES2D )
             CSEF( IA2D1 ) = NRES2D
C IF1 ET IF2 NUMEROS DES FACES CONTENANT L'ARETE IAR
             IF1 = IFAC( 1 , IAR )
             IF2 = IFAC( 2 , IAR )
             DO 6 J = 1 , INC
               IAR1 = ICOUPE(J)
               IF( IAR1 .GT. 0 ) THEN
C IF1 FACE COMMUNE AUX 2 ARETES
                IF (IFAC(1,IAR1).EQ.IF1 .OR. IFAC(2,IAR1).EQ.IF1) THEN
                  IF = IF1
               GOTO 7
                END IF
C IF2 FACE COMMUNE AUX 2 ARETES
                IF (IFAC(1,IAR1).EQ.IF2 .OR. IFAC(2,IAR1).EQ.IF2) THEN
                   IF = IF2
               GOTO 7
                END IF
               ELSE
                IF( IAR1 .LT. 0 ) THEN
                   IAR1 = - IAR1
C IF1 CONTIENT LE NOEUD IAR1 DE L'EF ET L'ARETE
                   IF ( IF1 .EQ. NOFAC (1,IAR1)
     +             .OR. IF1 .EQ. NOFAC (2,IAR1)
     +             .OR. IF1 .EQ. NOFAC (3,IAR1) ) THEN
                      IF = IF1
               GOTO 7
                   END IF
C IF2 CONTIENT LE NOEUD IAR1 DE L'EF ET L'ARETE
                   IF ( IF2 .EQ. NOFAC (1,IAR1)
     +             .OR. IF2 .EQ. NOFAC (2,IAR1)
     +             .OR. IF2 .EQ. NOFAC (3,IAR1) ) THEN
                      IF = IF2
               GOTO 7
                   END IF
                END IF
               END IF
    6          CONTINUE
C RECHERCHE DE LA FACE COMMUNE AU NOEUD 1 ET INC DE L'ELEMENT
                   IF = IF1
                   IF ( IF2 .EQ. IFP1
     +             .OR. IF2 .EQ. IFP2
     +             .OR. IF2 .EQ. IFP3 ) IF = IF2
    7          CONTINUE
C TRAITEMENT DU CAS OU L'ELEMENT CREE EST SUR UNE LIMITE REFERENCEE
               IF( INING .EQ. 1 ) THEN
C ARETE A LE MEME NUMERO DE FRONTIERE QUE LA FACE
                 CSEF( IP2D + I ) = M( IPOS + IF )
C NOEUD A LE MEME NUMERO DE FRONTIERE QUE L'ARETE
                 CSEF( IP2D + INC + I ) = M( IPOS + NFAC3D + IAR)
               END IF
            ELSE
C CAS POINTS = NOEUD DU MAILLAGE 3D
               IAR = - IAR
               NSOM1 = M( IA1  + IAR )
               CALL PTMAIL ( NSOM1 , 0 , PTM , M(IANOP4) , NTYP ,
     +                     IARE , CNOD , AREP , BREP , NSOM2D , NRES2D )
               CSEF( IA2D1 ) = NRES2D
C
               IF1 = NOFAC( 1 , IAR )
               IF2 = NOFAC( 2 , IAR )
               IF3 = NOFAC( 3 , IAR )
             DO 8 J = 1 , INC
               IAR1 = ICOUPE(J)
               IF( IAR1 .GT. 0 ) THEN
C IF1 FACE COMMUNE AUX 2 ARETES
                IF (IFAC(1,IAR1).EQ.IF1 .OR. IFAC(2,IAR1).EQ.IF1) THEN
                  IF = IF1
               GOTO 9
                END IF
C IF2 FACE COMMUNE AUX 2 ARETES
                IF (IFAC(1,IAR1).EQ.IF2 .OR. IFAC(2,IAR1).EQ.IF2) THEN
                   IF = IF2
               GOTO 9
                END IF
C IF3 FACE COMMUNE AUX 2 ARETES
                IF (IFAC(1,IAR1).EQ.IF3 .OR. IFAC(2,IAR1).EQ.IF3) THEN
                   IF = IF3
               GOTO 9
                END IF
               ELSE
                IF( IAR1 .LT. 0 ) THEN
                   IAR1 = - IAR1
C IF1 CONTIENT LE NOEUD IAR1 DE L'EF ET L'ARETE
                   IF ( IF1 .EQ. NOFAC (1,IAR1)
     +             .OR. IF1 .EQ. NOFAC (2,IAR1)
     +             .OR. IF1 .EQ. NOFAC (3,IAR1) ) THEN
                      IF = IF1
               GOTO 9
                   END IF
C IF2 CONTIENT LE NOEUD IAR1 DE L'EF ET L'ARETE
                   IF ( IF2 .EQ. NOFAC (1,IAR1)
     +             .OR. IF2 .EQ. NOFAC (2,IAR1)
     +             .OR. IF2 .EQ. NOFAC (3,IAR1) ) THEN
                      IF = IF2
               GOTO 9
                   END IF
C IF3 CONTIENT LE NOEUD IAR1 DE L'EF ET L'ARETE
                   IF ( IF3 .EQ. NOFAC (1,IAR1)
     +             .OR. IF3 .EQ. NOFAC (2,IAR1)
     +             .OR. IF3 .EQ. NOFAC (3,IAR1) ) THEN
                      IF = IF3
               GOTO 9
                   END IF
                END IF
               END IF
    8          CONTINUE
C RECHERCHE DE LA FACE COMMUNE AU NOEUD 1 ET INC DE L'ELEMENT
                   IF = IF1
                   IF ( IF2 .EQ. IFP1
     +             .OR. IF2 .EQ. IFP2
     +             .OR. IF2 .EQ. IFP3 ) IF = IF2
                   IF ( IF3 .EQ. IFP1
     +             .OR. IF3 .EQ. IFP2
     +             .OR. IF3 .EQ. IFP3 ) IF = IF3
    9          CONTINUE
C TRAITEMENT DU CAS OU L'ELEMENT CREE EST SUR UNE LIMITE REFERENCEE
               IF( INING .EQ. 1 ) THEN
C ARETE A LE MEME NUMERO DE FRONTIERE QUE LA FACE
                 CSEF( IP2D + I ) = M( IPOS + IF )
C NOEUD A LE MEME NUMERO QUE LE NOEUD 3D EQUIVALENT
                 CSEF( IP2D + INC + I ) = M( IPOS + NFAC3D + NAREF+ IAR)
               END IF
            END IF
         I1 = J
         I = I + 1
         IF( I .LE. INC ) GOTO 5
         END IF
C   VERIFICATION DE L'ORIENTATION DE LA FACE PLANE
         CALL SWAP( CSEF( IA2D + 1 ) , CNOD )
         NMAE1 = CSEF( IA2D + 2 )
         IA2D = IA2D + 4 + INC + NMAE1
      END IF
C   CAS OU LES PTS ET LES NOEUDS NE SONT PAS CONFONDUS
      IA = IA + NNO + 4
      IF(NCOPNP.EQ.0) THEN
         NPO = M( IA + 1 )
         IA  = IA + 1 + NPO
      END IF
C   CAS OU IL Y A DES  MOTS A SUIVRE EF A LA FRONTIERE
      IF( NMAE .NE. 0 ) THEN
         IA  = IA + 1
         INING = M( IA )
         GOTO ( 11 , 12 , 13 ) , INING
C   INING -->   1    2    3
   11    CONTINUE
C
C    NOMBRE DE FACES
            IA=IA+NBFACE(NCGE)
   12    CONTINUE
C
C    NOMBRE D'ARETES
            IA=IA+NBARET(NCGE)
   13    CONTINUE
C
C    NOMBRE DE SOMMETS
            IA=IA+NBSOME(NCGE)
      END IF
      END
