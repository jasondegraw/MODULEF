      SUBROUTINE TRGDEB(NE,MARQ,VOIS,NTDEP)

C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RECHERCHE DU TRIANGLE DE DEPART : 
C ---   ON COMMENCE PAR RECHERCHER UN TRIANGLE AVEC 2 ARETES FRONTIERES
C       (CAS = 2), PUIS UN TRIANGLE AVEC UNE ARETE FRONTIERE (CAS = 1),
C       PUIS AVEC ZERO ARETE FRONTIERE (CAS = 0).
C
C IN :
C --
C NE    : NOMBRE D'ELEMENTS DE LA TRIANGULATION DE DEPART.
C MARQ  : TABLEAU DES MARQUES DES ELEMENTS DE LA TRIANGULATION INITIALE.
C VOIS  : TABLEAU DES NUMEROS DES ELEMENTS VOISINS DES TRIANGLES.
C
C OUT : 
C ---
C NTDEP : NUMERO DU TRIANGLE DE DEPART.
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

      INTEGER NE
      INTEGER MARQ(NE),VOIS(3,NE)
      INTEGER NTDEP

      CAS = 2

 40   CONTINUE

      DO 10 I = 1,NE
         IF (MARQ(I).EQ.0) THEN
            IF (CAS.NE.0) THEN
               K = 0
               DO 20 J = 1,3
                  IF (VOIS(J,I).LE.0)  K = K + 1
 20            CONTINUE
               IF (CAS.NE.K) GOTO 10
            ENDIF
            NTDEP = I
            GOTO 30
         ENDIF
 10   CONTINUE
      CAS = CAS - 1
      IF (CAS.GE.0) GOTO 40
 30   CONTINUE

      END

