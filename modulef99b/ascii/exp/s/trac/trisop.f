      SUBROUTINE TRISOP ( CSEF , NE2D , NSOM2D , NONO2D , CNOD , CVAL
     +                    , ITRI , ISD , NT2D, NBRSD , NSD )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     CONSTRUCTION D'UN MAILLAGE 2D FORME DE TRIANGLES A PARTIR
C ---       D'UN MAILLAGE QUELCONQUE
C ......................................................................
C PROGRAMMEURS : MEDIONI JEAN-LUC RNUR (DSCIT) 6 DECEMBRE 1985
C                GROS YVES        RNUR (DMPB)    FEVRIER  1986
C ......................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  CSEF   : DESCRIPTION DU MAILLAGE 2D ( CF NOP5 )
C  NE2D   : NOMBRE D'ELEMENTS DANS CSEF
C  NSOM2D : NOMBRE DE SOMMETS DU MAILLAGE 2D EN POLYGONES CONVEXES
C  CNOD   : COORDONNEES DES NOEUDS DANS LE PLAN 2D
C  CVAL   : VALEURS AUX NOEUDS DU PLAN
C  NBRSD  : NOMBRE DE SOUS-DOMAINES A TRAITER (NBRSD=0 : TOUS LES SD)
C  NSD    : LISTE DES SD ETUDIES
C SORTIE
C  NONO2D : NOMBRE DE NOEUDS DU MAILLAGE 2D TRIANGULE EN P1
C  ITRI   : DESCRIPTION DES TRIANGLES
C  ISD    : TABLEAU DES NUMEROS DES S-D ASSOCIES A CHAQUE TRIANGLE
C  NT2D   : NOMBRE DE TRIANGLES
C ....................................................................
      INTEGER   ITRI(3,*)
      INTEGER   ISD(*)
      INTEGER   CSEF(*)
      INTEGER   NSD(*)
      DIMENSION CNOD (2,*) , CVAL (*)
C 1- INITIALISATION
      NONO2D = NSOM2D
      NT2D   = 0
      IA     = 0
C 2- GENERATION DU MAILLAGE TRIANGULAIRE
C    2-1 CAS OU TOUS LES SD SONT PRIS EN COMPTE ( NBRSD = 0 )
C       2-1-1 BOUCLE SUR LES ELEMENTS DU MAILLAGE 2D CONTENU DANS CSEF
      IF ( NBRSD .EQ. 0 ) THEN
        DO 1 I = 1 , NE2D
C                    NOMBRE DE MOTS A SUIVRE
            NMAE = CSEF( IA + 2 )
C                    NUMERO DE SOUS-DOMAINE DE L'ELEMENT
            ND   = CSEF( IA + 3 )
C                    NOMBRE DE NOEUDS DE L'EF
            NNO  = CSEF( IA + 4 )
C       2-1-2 TRAITEMENT DU I-IEME ELEMENT CONTENU DANS CSEF
            IA  = IA + 4
            IF ( NNO .EQ.3 ) THEN
C                      1 TRIANGLE SUPPLEMENTAIRE :
               NT2D = NT2D + 1
C                      NUMERO DE SOUS-DOMAINE :
               ISD ( NT2D ) = ND
C                      NUMEROS DES NOEUDS :
               ITRI ( 1 , NT2D ) = CSEF ( IA + 1 )
               ITRI ( 2 , NT2D ) = CSEF ( IA + 2 )
               ITRI ( 3 , NT2D ) = CSEF ( IA + 3 )
            ELSE
C               NOEUD SUPPLEMENTAIRE : CENTRE DE GRAVITE DU POLYGONE
               NONO2D = NONO2D + 1
C                       COORDONNEES :
               CNOD ( 1 , NONO2D ) = 0.
               CNOD ( 2 , NONO2D ) = 0.
               CVAL ( NONO2D )     = 0.
C
               DO 2 J = 1 , NNO
                  CNOD(1,NONO2D)=CNOD(1,NONO2D)+CNOD(1,CSEF(IA+J))/NNO
                  CNOD(2,NONO2D)=CNOD(2,NONO2D)+CNOD(2,CSEF(IA+J))/NNO
                  CVAL(NONO2D)  =CVAL(NONO2D)  +CVAL(CSEF(IA+J))/NNO
    2          CONTINUE
C
C                       NNO TRIANGLES SUPPLEMENTAIRES
               DO 3 J = 1 , NNO
                  NT2D = NT2D + 1
C                       NUMERO DE SOUS-DOMAINE :
                  ISD ( NT2D ) = ND
C                      NUMEROS DES NOEUDS :
                  IF ( J .NE. NNO ) THEN
                     J1 = J + 1
                  ELSE
C                    DERNIER TRIANGLE :
                     J1 = 1
                  END IF
C
                  ITRI ( 1 , NT2D ) = CSEF ( IA + J )
                  ITRI ( 2 , NT2D ) = CSEF ( IA + J1 )
                  ITRI ( 3 , NT2D ) = NONO2D
    3          CONTINUE
            END IF
            IA  = IA + NNO + NMAE
    1   CONTINUE
      ELSE
C    2-2 CAS OU LES SD SONT PRIS EN COMPTE DANS LE TABLEAUX NSD
C       2-2-1 BOUCLE SUR LES ELEMENTS DU MAILLAGE 2D CONTENU DANS CSEF
        DO 5 I = 1 , NE2D
C                    NOMBRE DE MOTS A SUIVRE
            NMAE = CSEF( IA + 2 )
C                    NUMERO DU SOUS DOMAINE DE L'ELEMENT
            ND   = CSEF( IA + 3 )
C                    NOMBRE DE NOEUDS DE L'EF
            NNO  = CSEF( IA + 4 )
            IA  = IA + 4
            DO 4 K = 1 , NBRSD
               IF ( ND .EQ. NSD( K ) ) THEN
C       2-2-2 TRAITEMENT DU I-IEME ELEMENT CONTENU DANS CSEF
                  IF ( NNO .EQ.3 ) THEN
C                      1 TRIANGLE SUPPLEMENTAIRE :
                     NT2D = NT2D + 1
C                      NUMERO DE SOUS-DOMAINE :
                     ISD ( NT2D ) = ND
C                      NUMEROS DES NOEUDS :
                     ITRI ( 1 , NT2D ) = CSEF ( IA + 1 )
                     ITRI ( 2 , NT2D ) = CSEF ( IA + 2 )
                     ITRI ( 3 , NT2D ) = CSEF ( IA + 3 )
                  ELSE
C                POINT SUPPLEMENTAIRE : CENTRE DE GRAVITE DU POLYGONE
                     NONO2D = NONO2D + 1
C                       COORDONNEES :
                     CNOD ( 1 , NONO2D ) = 0.
                     CNOD ( 2 , NONO2D ) = 0.
                     CVAL ( NONO2D )     = 0.
C
                     DO 6 J = 1 , NNO
               CNOD(1,NONO2D)=CNOD(1,NONO2D)+CNOD(1,CSEF(IA+J))/NNO
               CNOD(2,NONO2D)=CNOD(2,NONO2D)+CNOD(2,CSEF(IA+J))/NNO
               CVAL(NONO2D)  =CVAL(NONO2D)  +CVAL(CSEF(IA+J))/NNO
    6                CONTINUE
C
C                       NNO TRIANGLES SUPPLEMENTAIRES
                     DO 7 J = 1 , NNO
                        NT2D = NT2D + 1
C                       NUMERO DE SOUS-DOMAINE :
                        ISD ( NT2D ) = ND
C                      NUMEROS DES NOEUDS :
                        IF ( J .NE. NNO ) THEN
                           J1 = J + 1
                        ELSE
C                    DERNIER TRIANGLE :
                           J1 = 1
                        END IF
C
                        ITRI ( 1 , NT2D ) = CSEF ( IA + J )
                        ITRI ( 2 , NT2D ) = CSEF ( IA + J1 )
                        ITRI ( 3 , NT2D ) = NONO2D
    7                CONTINUE
                  END IF
               END IF
    4       CONTINUE
            IA  = IA + NNO + NMAE
    5   CONTINUE
      END IF
      END
