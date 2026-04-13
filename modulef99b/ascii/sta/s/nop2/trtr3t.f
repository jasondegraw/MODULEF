      SUBROUTINE TRTR3T(M,NNO,NONEU,NMAE,NFRON,IA5E,
     +                  COOR,IA5S,NEL,NOE)  
C ...........................................................
      DIMENSION M(*),IP(4),NOARET(7,3),
     +               COOR(2,*),NONEU(*),NFRON(*)
      DATA IP  / 2,3,1,2 /
      DO 1 I = 1,7
      DO 1 J = 1,3    
        NOARET(I,J) = 0
    1 CONTINUE
      IF (NMAE.NE.0) THEN
C
C        TRAITEMENT DES ARETES
C        ---------------------
         INING = NFRON(1)
         IF (INING.EQ.3)  THEN
C            NUMEROS DES SOMMETS
C            --------------------
             DO 2 I=1,3
                IF (NFRON(1+I).NE.0) THEN
                   NOARET(1,I)       = 3
                   NOARET(5,I)       = NFRON(1+I)
                   NOARET(1,IP(I+1)) = 3
                   NOARET(6,IP(I+1)) = NFRON(1+I)
                END IF
    2        CONTINUE
          ELSE
C            NUMEROS DES ARETES
C            -------------------
             DO 3 I=1,3
                IF (NFRON(1+I).NE.0) THEN
                   NOARET(1,I)       = 2
                   NOARET(2,I)       = NFRON(I+1)
                END IF
    3        CONTINUE   
C            NUMEROS DES SOMMETS
C            -------------------
             DO 4 I=1,3
                IF (NFRON(4+I).NE.0) THEN  
                   IF (NOARET(1,I) .EQ. 0)
     +                 NOARET(1,I)   = 3
                   NOARET(5,I)       = NFRON(4+I)
                   IF (NOARET(1,IP(I+1)) .EQ. 0)
     +                 NOARET(1,IP(I+1)) = 3
                   NOARET(6,IP(I+1)) = NFRON(4+I)
                END IF
    4        CONTINUE
           END IF
      END IF
C
C     DIVISER UN TRIANGLE  EN 3 TRIANGLES P1
C     --------------------------------------
      DO 11 J =1,3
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
C           NUMEROS DES NOEUDS
            IA5S    = IA5S + 1
            M(IA5S) = NONEU(J)
            IA5S    = IA5S + 1
            M(IA5S) = NONEU(IP(J))
            IA5S    = IA5S + 1
            M(IA5S) = NOE+NEL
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
   11 CONTINUE
C
C     LES COORDONNEES
C     ---------------
      DO 14 JJ = 1,2
          X = 0.
          DO 15 I = 1,3
             X = X+ COOR(JJ,NONEU(I))
   15     CONTINUE
          COOR(JJ,NOE+NEL) = X/3.
   14 CONTINUE
      END
