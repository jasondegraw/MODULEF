      SUBROUTINE ASDIAD(NODL,NDLEL,LVECT,LSUP,AA,LAA,A,LA,
     +                  MU,NTDL,NCODSA)
C .....................................................................
C     BUT : ASSEMBLAGE VECTORIEL D'UNE MATRICE DIAGONALE
C     ---
C .....................................................................
      DIMENSION AA(LSUP,LAA),NODL(LSUP,NDLEL),A(LA),MU(NTDL+1)
      DOUBLE PRECISION AA,A
      IF (NCODSA .NE. 4) THEN
         DO 1 J=1,NDLEL
CDIR$ IVDEP
            DO 2 LV = 1,LSUP
               A(NODL(LV,J)) = A(NODL(LV,J)) + AA(LV,J)
   2        CONTINUE
   1     CONTINUE
      ELSE
         DO 3 J=1,NDLEL
CDIR$ IVDEP
            DO 4 LV = 1,LSUP
               A(MU(NODL(LV,J)+1)) = A(MU(NODL(LV,J)+1)) + AA(LV,J)
   4        CONTINUE
   3     CONTINUE
      END IF
      END
