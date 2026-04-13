      SUBROUTINE AREVOI(NE,SIMP,VOIS,AVOI)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : REMPLIT LE TABLEAU AVOI DES NUMEROS (LOCAUX) DES ARETES VOISINES
C ---   DES TRIANGLES D'UN MAILLAGE.
C
C IN :
C --
C NE   : NOMBRE DE TRIANGLES DU MAILLAGE.
C SIMP : TABLEAU DES NUMEROS DES SOMMETS DES TRIANGLES.
C VOIS : TABLEAU DES NUMEROS DES ELEMENTS VOISINS DES TRIANGLES.
C
C OUT :
C ---
C AVOI : TABLEAU DES NUMEROS DES ARETES VOISINES DES TRIANGLES.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J.F. BOUGEL  INRIA SIMULOG 1993
C ......................................................................
      INTEGER NE
      INTEGER SIMP(3,NE),VOIS(3,NE)
      INTEGER AVOI(3,NE)

      INTEGER MOD3(3)
      DATA MOD3 /2,3,1/

      DO 10 J = 1,NE
         DO 20 I = 1,3
            NTADJ = VOIS(I,J)
            IF (NTADJ.EQ.0) THEN
               AVOI(I,J) = 0
            ELSE
               NORGA = SIMP(MOD3(I),J)
               IF (SIMP(1,NTADJ).EQ.NORGA) THEN
                  AVOI(I,J) = 2
               ELSE
                  IF (SIMP(2,NTADJ).EQ.NORGA) THEN
                     AVOI(I,J) = 3
                  ELSE
                     AVOI(I,J) = 1
                  ENDIF
               ENDIF
            ENDIF
 20      CONTINUE
 10   CONTINUE

      END

