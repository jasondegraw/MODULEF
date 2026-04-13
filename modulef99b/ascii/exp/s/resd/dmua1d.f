      SUBROUTINE DMUA1D(NTDL,IFRON,NOEFF,IAMA4,LAMA5,IAMA5,AMA6,MUA4,
     &                  DMUA5,LMUA5,NBREMO,I5,ND)
C ....................................................................
C     PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C ...............................................................
      DOUBLE PRECISION AMA6,DMUA5
      DIMENSION IFRON(NOEFF,2),IAMA4(0:NOEFF),IAMA5(LAMA5),
     &          AMA6(LAMA5*NBREMO),MUA4(0:NTDL),DMUA5(LMUA5/NBREMO)
C
C      CONSTRUIRE LA MATRICE RECTANGULAIRE CORESPONDANT AUX NOEUDS
C      DE LA FRONTIERE INTERNE
C
       IAMA4(0) = 0
       I5       = 0
       DO 1 K = 1,NOEFF
          IL    = IFRON(K,1)
          DO 3 IC = MUA4(IL-1)+1,MUA4(IL)
             IF (ABS(DMUA5(IC)).NE.0.) THEN
                  J         = IL - (MUA4(IL)-IC)
                  I5        = I5+1
                  IAMA5(I5) = J
                  AMA6(I5)  = DMUA5(IC)
             END IF
  3       CONTINUE
C
C         PARTIE TRIANGULAIRE SUPERIEURE
C         -------------------------------
          DO 2 J =  IL+1 ,NTDL
             JMIN = J-(MUA4(J)-MUA4(J-1))+1
             IF (IL .GE. JMIN) THEN
C               A(I,J) = DMUA5(MUA4(I)+J-I
                IF ( ABS(DMUA5(MUA4(J)+IL-J)).NE.0.) THEN
                  I5        = I5+1
                  IAMA5(I5) = J
                  AMA6(I5)  = DMUA5(MUA4(J)+IL-J)
                END IF
              END IF
  2       CONTINUE
          IAMA4(K) = I5
  1    CONTINUE
       END
