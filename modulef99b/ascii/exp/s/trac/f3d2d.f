      SUBROUTINE F3D2D( ITEST , NE2D , CSEF , CPOLY )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     VERIFICATION QUE LE DERNIER ELEMENT N'EST PAS DEJA DANS
C ---       LE TABLEAU CSEF DES EF
C ......................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 17 DECEMBRE 1985
C ......................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  ITEST  : SI ITEST = 0 =>  CONTROLE SI L'ELEMENT EXISTE DEJA
C           SI ITEST = 1 =>  VERIFICATION DES MOTS A SUIVRE
C  NE2D   : NOMBRE D'EF DANS LE MAILLAGE ( Y COMPRIS CELUI TESTE )
C  CPOLY  : DEFINITION DU DERNIER ELEMENT DU MAILLAGE
C  CSEF   : TABLEAU DECRIVANT LES EF DU MAILLAGE
C ....................................................................
      INTEGER  CSEF(*)
      INTEGER  CPOLY(*)
C 0-INITIALISATION DES PARAMETRES  DE L'ELEMENT
      INC  = CPOLY ( 4 )
C 1- RECHERCHE DU NUMERO DES 3 PREMIERS SOMMETS DU POLYGONE
      IF ( ITEST .EQ. 0 ) THEN
         I1   = CPOLY ( 5 )
         I2   = CPOLY ( 6 )
         I3   = CPOLY ( 7 )
C 2- PARCOURS DES EF POUR VOIR S'IL EXISTE UN EF CONTENANT I1 ,I2 ET I3
C                    INITIALISATION DU POINTEUR IA
         IA = 0
         DO 1 I = 1 , NE2D - 1
C                    NOMBRE DE MOTS A SUIVRE
             NMAE = CSEF( IA + 2 )
C                    NOMBRE DE NOEUDS DE L'EF
             NNO  = CSEF( IA + 4 )
C                    INCREMENTATION DU POINTEUR IA
             IA1 = IA + 5
             IA  = IA + 4 + NNO
             ITEST = 0
             DO 2 J = IA1, IA
                NSOM = CSEF( J )
                IF( NSOM .EQ. I1 .AND.
     +              NSOM .EQ. I2 .AND.
     +              NSOM .EQ. I3 ) ITEST = ITEST + 1
    2        CONTINUE
C                    TEST : EF NUMERO I EST LE MEME QUE CELUI TESTE
             IF ( ITEST .EQ. 3 ) THEN
                NE2D = NE2D - 1
                RETURN
             END IF
C                    INCREMENTATION DU POINTEUR IA
             IA = IA + NMAE
    1    CONTINUE
      END IF
C 3- VERIFICATION DES ARETES SUR LES FRONTIERES REFERENCEES
C    3-1 INITIALISATION
      NMAE = CPOLY( 2 )
      IF ( NMAE .NE. 0 ) THEN
C    3-2 TRAITEMENT DE L'ARETE INC
        IA   = 5  + INC
        IA1  = IA + INC
        I1 = INC
        DO 3 I = 1 , INC
C    3-3 NUMERO DE REF. DE L'ARETE EGAL A CELUI DE CES EXTREMITES .
          IF( CPOLY( IA1+I1 ) .EQ. CPOLY( IA1+I ) ) THEN
             CPOLY( IA + I1 ) = CPOLY( IA1+I1 )
          END IF
          I1 = I
    3   CONTINUE
      END IF
      END
