      SUBROUTINE NUMIX2(NOE,IVOIS,LVOIS,MUNE,NREF,NNEW,NBFR,NOFR)
C     ............................................................
      DIMENSION IVOIS(LVOIS),MUNE(NOE+1),NNEW(NOE),NOFR(NBFR),
     +          NREF(NOE)
C
C     INITIALISATION
C     --------------
      DO 1 I = 1,NOE
         NNEW(I) = I
  1   CONTINUE
C
C     BOUCLE SUR LES NOEUDS
C     ---------------------
C     MODIFIER LES NUMEROS DE REFERENCE : GARDER QUE LES BLOQUES
      DO 2 N = 1,NOE
C        VERIFIER SI LE NOEUD N A UNE REFERENCE BLOQUEE
         DO 3 I = 1,NBFR
            IF (NREF(N) .EQ. NOFR(I)) GO TO 2
  3      CONTINUE
         NREF(N) = 0
  2   CONTINUE
      DO 4 N = 1,NOE
         IF (NREF(N) .NE. 0) THEN
C
C            BOUCLE SUR LES VOISINS DE N
C
             NPETIT = NOE
             DO 5 I = MUNE(N), MUNE(N+1)-1
               IF (NREF(IVOIS(I)) .EQ. 0)
     +            NPETIT = MIN(NPETIT,NNEW(IVOIS(I)))
  5          CONTINUE
             IF (NPETIT .GT. N) THEN
                NNEW(N)      = NPETIT
                NNEW(NPETIT) = N
             END IF
         END IF
  4   CONTINUE
      END
