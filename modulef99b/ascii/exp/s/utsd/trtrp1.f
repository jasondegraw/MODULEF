      SUBROUTINE TRTRP1(M,NNO,NONEU,NPO,NOPOI,NMAE,NFRON,COORE,IA5E,
     +                  COORS,IA5S,NEL)
      DIMENSION M(*),IDIV(3,6),IP(3),NOARET(7,6),COORE(2,*),
     +               COORS(2,*),NONEU(*),NOPOI(*),NFRON(*)
      DATA IDIV/ 1,7,6,  1,4,7,  2,7,4,  2,5,7, 3,7,5,  3,6,7 /
      DATA IP  / 2,3,1 /
      IF (NMAE.NE.0) THEN
C
C        TRAITEMENT DES ARETES
C        ---------------------
         DO 1 I = 1,7
         DO 1 J = 1,6
           NOARET(I,J) = 0
    1    CONTINUE
         INING = NFRON(1)
         IF (INING.EQ.3)  THEN
C            NUMEROS DES SOMMETS
C            --------------------
             DO 2 I=1,3
                IF (NFRON(1+I).NE.0) THEN
                   NOARET(1,2*I-1) = 3
                   NOARET(5,2*I-1) = NFRON(1+I)
                   NOARET(1,2*I)   = 3
                   NOARET(5,2*I)   = NFRON(1+I)
                END IF
    2        CONTINUE
          ELSE
C            NUMEROS DES ARETES
C            -------------------
             DO 3 I=1,3
                IF (NFRON(1+I).NE.0) THEN
                   NOARET(1,2*I)       = 2
                   NOARET(1,2*IP(I)-1) = 2
                   NOARET(2,2*I)       = NFRON(I+1)
                   NOARET(6,2*I)       = NFRON(I+1)
                   NOARET(4,2*IP(I)-1) = NFRON(I+1)
                   NOARET(7,2*IP(I)-1) = NFRON(I+1)
                END IF
    3        CONTINUE
C            NUMEROS DES SOMMETS
C            -------------------
             DO 4 I =1,3
                IF (NFRON(I+4).NE.0) THEN
                    IF (NOARET(1,2*I-1) .EQ. 0)
     +                  NOARET(1,2*I-1)   = 3
                    NOARET(5,2*I-1)   = NFRON(I+4)
                    IF (NOARET(1,2*IP(I)) .EQ. 0)
     +                  NOARET(1,2*IP(I)) = 3
                    NOARET(5,2*I)     = NFRON(I+4)
                    END IF
    4          CONTINUE
          END IF
      END IF
C
C     DIVISER UN TRIANGLE DE RUAS EN 6 TRIANGLES P1
C     ----------------------------------------------
      DO 11 J =1,6
            IA5S = IA5S + 1
            M(IA5S) = 3
            IA5S    = IA5S + 1
            IF (NOARET(1,J).EQ.0) THEN
                NMA = 0
            ELSE IF(NOARET(1,J).EQ.2) THEN
                NMA = 7
            ELSE
                NMA = 4
            END IF
            M(IA5S) = NMA
            IA5S    = IA5S +1
            M(IA5S)  = M(IA5E+3)
            IA5S    = IA5S + 1
            M(IA5S) = 3
            DO 12 I =1,3
                  IA5S    = IA5S + 1
                  M(IA5S) = NONEU(IDIV(I,J))
   12       CONTINUE
            IF (NOARET(1,J).NE.0) THEN
               IA5S    = IA5S + 1
               M(IA5S) = NOARET(1,J)
               IA5     = IA5S + 1
               IF (NOARET(1,J).EQ.3) THEN
                  IAF  = 5
                  LF   = 3
                  IA5S = IA5S +3
               ELSE IF(NOARET(1,J).EQ.2) THEN
                  IAF  = 2
                  LF   = 6
                  IA5S = IA5S + 6
               END IF
               CALL TRTATA(NOARET(IAF,J),M(IA5),LF)
            END IF
C
C           LES COORDONNEES
C           ---------------
            DO 14 JJ = 1,2
                X = 0.
                DO 15 I = 1,3
                  COORS(JJ,NONEU(I))   = COORE(JJ,NOPOI(I))
                  COORS(JJ,NONEU(I+3)) = (COORE(JJ,NOPOI(I))+
     +                                   COORE(JJ,NOPOI(IP(I))))*0.5
                  X = X+ COORS(JJ,NONEU(I))
   15           CONTINUE
                COORS(JJ,NONEU(7)) = X/3.
   14       CONTINUE
   11 CONTINUE
      END
