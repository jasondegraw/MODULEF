      SUBROUTINE TRQ2Q1 (M,NNO,NONEU,NPO,NOPOI,NMAE,NFRON,COORE,IA5E,
     +                  COORS,IA5S,NEL)
C
C
      DIMENSION M(*),IDIV(4,4),IP(4),NOARET(9,4),COORE(2,*),
     +               COORS(2,*),NONEU(*),NOPOI(*),NFRON(*)
      DATA IDIV/ 1,5,9,8,  2,6,9,5,  3,7,9,6, 4,8,9,7 /
      DATA IP  / 2,3,4,1/
 100  FORMAT ('1X, %% CAS NON TRAITE , NNO = ', I5)
C     
      IMPRIM = IINFO('IMPRIMANTE')
C                
      IF (NNO.EQ.9) THEN
C                                           
C
C     TRAITEMENT DES ARETES
C     ---------------------
      DO 1 I = 1,9
      DO 1 J = 1,4
           NOARET(I,J) = 0
    1 CONTINUE          
C
      IF(NMAE.EQ.0) GO TO 10
C
      INING = NFRON(1)
      IF (INING.EQ.3)
     +    THEN
C              NUMEROS DES SOMMETS
C              --------------------
               DO 2 I=1,4 
                    IF (NFRON(1+I).NE.0) THEN
                                         NOARET(1,I) = 3
                                         NOARET(6,I) = NFRON(1+I)
                    END IF
    2          CONTINUE
          ELSE
C              NUMEROS DES ARETES
C              -------------------
               DO 3 I=1,4
                    IF(NFRON(1+I).NE.0) THEN
                                        NOARET(1,I)     = 2
                                        NOARET(1,IP(I)) = 2
                                        NOARET(2,I)     = NFRON(I+1)
                                        NOARET(6,I)     = NFRON(I+1)
                                        NOARET(7,I)     = NFRON(I+1)
                                        NOARET(5,IP(I)) = NFRON(I+1)
                                        NOARET(6,IP(I)) = NFRON(I+1)
                                        NOARET(9,IP(I)) = NFRON(I+1)
                    END IF
    3          CONTINUE
C              NUMEROS DES SOMMETS
C              -------------------
                DO 4 I =1,4
                    IF(NFRON(I+5).NE.0) THEN
                                        NOARET(6,I)     = NFRON(I+5)
                    END IF
    4          CONTINUE
      END IF
   10 CONTINUE
C
C     DIVISER UN QUADRANGLE Q2 EN 4 QUADRANGLES Q1
C     --------------------------------------------
C
      DO 11 J =1,4
            IA5S = IA5S + 1
            M(IA5S) = 4
            IA5S    = IA5S + 1
            IF(NOARET(1,J).EQ.0) THEN
                                 NMA = 0
                                 ELSE IF(NOARET(1,J).EQ.2) THEN
                                                           NMA = 9
                                                           ELSE
                                                           NMA = 5
            END IF
            M(IA5S) = NMA
            IA5S    = IA5S +1
            M(IA5S)  = M(IA5E+3)
C
            IA5S    = IA5S + 1
            M(IA5S) = 4
            DO 12 I =1,4
                  IA5S    = IA5S + 1
                  M(IA5S) = NONEU(IDIV(I,J))
   12       CONTINUE
C
            IF(NOARET(1,J).EQ.0) GO TO 13
            IA5S    = IA5S + 1
            M(IA5S) = NOARET(1,J)
            IA5     = IA5S + 1
           IF(NOARET(1,J).EQ.3) THEN
                                 IAF  = 6
                                 LF   = 4
                                 IA5S = IA5S + 4
            END IF
           IF(NOARET(1,J).EQ.2) THEN
                                 IAF  = 2
                                 LF   = 8
                                 IA5S = IA5S + 8
            END IF
            CALL TRTATA(NOARET(IAF,J),M(IA5),LF)
   13       CONTINUE
C
C           LES COORDONNEES
C           ---------------
            DO 14 JJ = 1,2
            DO 15 I = 1,4
                  COORS(JJ,NONEU(I))   = COORE(JJ,NOPOI(I))
                  COORS(JJ,NONEU(I+4)) = (COORE(JJ,NOPOI(I))+
     +                                   COORE(JJ,NOPOI(IP(I))))*0.5
   15       CONTINUE                
            COORS(JJ,NONEU(9)) = (COORE(JJ,NOPOI(1))+COORE(JJ,NOPOI(2))+
     +                   COORE(JJ,NOPOI(3)) + COORE(JJ,NOPOI(4)))*0.25
   14       CONTINUE                
   11 CONTINUE
C
      ELSE IF (NNO.EQ.8) THEN
         WRITE(IMPRIM,100) NNO
       ENDIF
C
      END
