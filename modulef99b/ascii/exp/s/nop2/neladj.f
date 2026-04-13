      SUBROUTINE NELADJ(NE,GEOM,NP,NOEL,I,NP1,NP2,NEAD)

C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RECHERCHE DE L'ELEMENT ADJACENT AU TRIANGLE I PAR L'ARETE
C ---   D'EXTREMITES NP1 ET NP2.
C
C
C                        *----------------*
C                        |                |
C                        |     NEAD       |     
C                        |                |
C                        |                |
C                    NP2 *----------------* NP1
C                         \              /   
C                          \            /     
C                           \    I     /             
C                            \        /      
C                             \      /
C                              \    /
C                               \  /
C                                \/ 
C                                
C
C
C IN :
C --
C NE      : NOMBRE D'ELEMENTS DE LA TRIANGULATION DE DEPART.
C GEOM    : TABLEAU DES NUMEROS DES SOMMETS DES ELEMENTS DU MAILLAGE.
C NP      : NOMBRE DE POINTS DU MAILLAGE.
C NOEL    : TABLEAU RESTITUANT POUR CHAQUE POINT LES ELEMENTS DONT IL
C           EST SOMMET.
C I       : NUMERO DU TRIANGLE COURANT.
C NP1,NP2 : NUMEROS DES EXTREMITES DE L'ARETE COURANTE.
C 
C OUT :
C ---
C NEAD   : NUMERO DE L'ELEMENT ADJACENT
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

      INTEGER NE,NP,NQUAD
      INTEGER GEOM(4,NE),NOEL(10,NP)
      INTEGER I,NP1,NP2,NEAD
      INTEGER MOD4(4),MOD3(3)
      DATA MOD4/2,3,4,1/
      DATA MOD3/2,3,1/

      NEAD = 0

      J = 2

 10   CONTINUE
      IF ((NEAD.EQ.0).AND.(J.LE.NOEL(1,NP1)+1)) THEN

         IF ( NOEL(J,NP1) .NE. I .AND.
     +        GEOM(4,NOEL(J,NP1)) .NE. 0 ) THEN

            K = 1
 20         CONTINUE
            IF ( GEOM(MOD4(K),NOEL(J,NP1)) .NE. NP1) THEN
               K = K + 1
               GOTO 20
            ENDIF
            
            IF ( GEOM(K,NOEL(J,NP1)) .EQ. NP2) THEN
               NEAD = NOEL(J,NP1)
            ENDIF
            
         ELSE
            
            IF ( NOEL(J,NP1) .NE. I) THEN
               
               K = 1
 30            CONTINUE
               IF (GEOM(MOD3(K),NOEL(J,NP1)).NE.NP1) THEN
                  K = K + 1
                  GOTO 30
               ENDIF
               
               IF ( GEOM(K,NOEL(J,NP1)) .EQ. NP2) THEN
                  NEAD = NOEL(J,NP1)
               ENDIF
               
            ENDIF
            
         ENDIF
         
         J = J + 1
         
         GOTO 10
         
      ENDIF
      
      END
