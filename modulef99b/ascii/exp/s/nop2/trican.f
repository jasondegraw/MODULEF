      SUBROUTINE TRICAN(MAXCAN,NBCAND,NOCAND,XYCAND,DISTC)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRIE LES CANDIDATS DU FRONT (POINTS DU FRONT DONT LA DISTANCE AU
C ---   SOMMET IDEAL C EST INFERIEURE OU EGALE A LA DISTANCE OPTIMALE D)
C       EN FONCTION DE LEURS DISTANCES CROISSANTES AU SOMMET IDEAL C.
C       LE TRI UTILISE EST UN TRI SHELL.
C
C IN :
C --
C MAXCAN : TAILLE MAXIMALE DES TABLEAUX DES CANDIDATS.
C NBCAND : NOMBRE DE CANDIDATS.
C
C IN / OUT :
C --------
C NOCAND : TABLEAU DES NUMEROS DES CANDIDATS.
C XYCAND : TABLEAU DES COORDONNEES DES CANDIDATS.
C DISTC  : TABLEAU DES DISTANCES DES CANDIDATS AU SOMMET IDEAL C.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................

      INTEGER MAXCAN,NBCAND
      INTEGER NOCAND(MAXCAN),XYCAND(2,MAXCAN),DISTC(MAXCAN)
      INTEGER ECART,I,J,ITEMP
      REAL TEMP
      LOGICAL PERMUT

      ECART = NBCAND / 2
10    CONTINUE
        IF (ECART .GT. 0) THEN
20        CONTINUE
            PERMUT = .FALSE.
            DO 30 I = 1,NBCAND-ECART
              J = I + ECART
              IF (DISTC(I) .GT. DISTC(J)) THEN
                PERMUT = .TRUE.
C-------------- PERMUTATION DES NUMEROS DES CANDIDATS ------------------
                ITEMP     = NOCAND(I)
                NOCAND(I) = NOCAND(J)
                NOCAND(J) = ITEMP
C-------------- PERMUTATION DES COORDONNEES DES CANDIDATS --------------
                TEMP        = XYCAND(1,I)
                XYCAND(1,I) = XYCAND(1,J)
                XYCAND(1,J) = TEMP
                TEMP        = XYCAND(2,I)
                XYCAND(2,I) = XYCAND(2,J)
                XYCAND(2,J) = TEMP
C-------------- PERMUTATION DES DISTANCES DES CANDIDATS AU SOMMET IDEAL
                TEMP     = DISTC(I)
                DISTC(I) = DISTC(J)
                DISTC(J) = TEMP
              ENDIF
30          CONTINUE
            IF (PERMUT) THEN
              GOTO 20
            ENDIF
          ECART = ECART / 2
          GOTO 10
        ENDIF
      END

