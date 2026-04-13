      SUBROUTINE DEFARV(POBS,PVU,NG4,NG5,NAFF,NAFFS,NBA,NFFF,C,IOP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : SELECTIONNER LES CHOSES VUES OU NON VUES
C  ---
C  ENTREE :
C  ------
C      NAFF   : TABLEAU DES ARETES FRONTIERES
C      NFFF   : TABLEAU DES ARETES DEFINIES VIA DES FACES
C      NG4    : TABLEAU GEO4
C      NG5    : TBLEAU GEO5
C      POBS   : POSITION DE L'OBSERVATEUR
C      PVU    : POSITION DU POINT VU
C      NBA    : NOMBRE D'ARETES
C      C      : COORDONNEES DES POINTS , TABLEAU GEO6
C      IOPT   : OPTION DU TRACE ( IOPTRA(1) )
C  SORTIE :
C  ------
C      NAFFS  : TABLEAU DES ARETES VISIBLES PAR L'OBSERVATEUR SELON
C               L'OPTION DEMANDE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT - INRIA - 1983  ( A.GOLGOLAB 1987 )
C  ...................................................................
      DIMENSION NG4(*),NG5(3,*),NAFF(NBA),NFFF(2,*),C(3,*),NAFFS(NBA)
      DIMENSION A(3),A1(3),A2(3),X(3),XM(3),POBS(3),PVU(3),JA(4)
      COMMON/ COMEPS / EPS
 1000 FORMAT('  **WARNING DEFARV : L''ARETE NUMERO ',I6,' D''ORIGINE '
     +        ,I8,' ET D''EXTREMITE ',I6,' EST DE LONGUEUR NULLE')
C
      LOGICAL COURBE
      IF ( IOP .EQ. 0 ) RETURN
C     ---   INITIALISATION DE NAFFS :
      DO 1 J=1,NBA
         NAFFS(J) = NAFF(J)
    1 CONTINUE
C     ---  BOUCLE :
      DO 200 IA=1,NBA
         IF ( NAFF(IA) .EQ. 0 ) GOTO 200
         II  = NAFF(IA)
         IF1 = NFFF(1,II) + 1
         IF2 = NFFF(2,II) + 1
         IF ( IF1 .LE. 1  .OR.  IF2 .LE. 1 ) THEN
C           ---- ARETE SUSPECTE
            NAFFS(IA) = - 1
            GO TO 200
         END IF
         IF ( IOP .GT. 6 ) GO TO 200
         COURBE = .FALSE.
         LF1 = NG4(IF1)
         LF2 = NG4(IF2)
         IF ( LF1.EQ.6 .OR. LF1.EQ.8 ) COURBE=.TRUE.
         IF ( LF2.EQ.6 .OR. LF2.EQ.8 ) COURBE=.TRUE.
         DO 10 J=1,LF1
            IF ( ABS(NG4(IF1+J)) .NE. IA ) GOTO 10
             LA1 = J
             GOTO 20
   10    CONTINUE
         CALL ARRET(1)
   20    DO 30 J=1,LF2
            IF ( ABS(NG4(IF2+J)) .NE. IA ) GOTO 30
            LA2 = J
            GOTO 40
   30    CONTINUE
         CALL ARRET(2)
   40    CONTINUE
         IA1 = ABS(NG4(IF1+MOD(LA1,LF1)+1))
         IA2 = ABS(NG4(IF2+MOD(LA2,LF2)+1))
C        ---- TESTES NECESSAIRE SI IL Y A DES ELEMENTS COURBES
         SENS1 = 1.
         SENS2 = 1.
         IF ( COURBE ) THEN
            KA1 = LA1 - 1
            KA2 = LA2 - 1
            IF ( KA1 .EQ. 0 ) KA1 = LF1
            IF ( KA2 .EQ. 0 ) KA2 = LF2
            JA(3) = ABS(NG4(IF1+KA1))
            JA(4) = ABS(NG4(IF2+KA2))
            JA(1) = IA1
            JA(2) = IA2
            DO 59 M = 1 , 3
               JATEST = JA(M)
               DO 61 N = M+1 , 4
                  IF ( JA(N).EQ.JATEST ) THEN
                     JA(M) = 0
                     JA(N) = 0
                     GOTO 62
                  ENDIF
   61          CONTINUE
   59       CONTINUE
   62       CONTINUE
            DO 63 M = 1 , 3
               IF ( JA(M) .NE. 0 ) THEN
                  IA1 = JA(M)
                  IF ( M .GT. 2 ) SENS1 = -1.
                  DO 64 N = M+1 , 4
                     IF ( JA(N) .NE. 0 ) THEN
                        IA2 = JA(N)
                        IF ( N .GT. 2 ) SENS2 = -1.
                        GOTO 65
                     ENDIF
   64             CONTINUE
               ENDIF
   63       CONTINUE
         ENDIF
   65    CONTINUE
C
         DO 50 I=1,3
            A (I) =   C(I,ABS(NG5(2,IA )))-C(I,ABS(NG5(1,IA )))
            A1(I) =   C(I,ABS(NG5(2,IA1)))-C(I,ABS(NG5(1,IA1)))
            A2(I) =   C(I,ABS(NG5(2,IA2)))-C(I,ABS(NG5(1,IA2)))
   50    CONTINUE
         X(1) = SQRT( A(1)*A(1) + A(2)*A(2) + A(3)*A(3) )
         X(2) = SQRT( A1(1)*A1(1) + A1(2)*A1(2) + A1(3)*A1(3) )
         X(3) = SQRT( A2(1)*A2(1) + A2(2)*A2(2) + A2(3)*A2(3) )
         DO 72 J = 1 ,3
           IF (X(J) .EQ. 0.) THEN
             IF ( J .EQ. 1) THEN
              IAR = IA
             ELSE IF(J .EQ. 2) THEN
              IAR = IA1
             ELSE
              IAR = IA2
             ENDIF
             IMPRIM= IINFO('I')
             WRITE(IMPRIM,1000) IAR,NG5(1,IAR),NG5(2,IAR)
         NAFFS(IA) = 0
         GOTO 200
         ENDIF
   72    CONTINUE
         DO 60 I=1,3
            A (I) = A(I)  / X(1)
            A1(I) = A1(I) / X(2) * SENS1
            A2(I) = A2(I) / X(3) * SENS2
   60    CONTINUE
         X(1) =  A(2)*A1(3) - A(3)*A1(2)
         X(2) =  A(3)*A1(1) - A(1)*A1(3)
         X(3) =  A(1)*A1(2) - A(2)*A1(1)
         IF ( IOP .LT. 0 .OR. IOP.EQ.4 ) GOTO 70
         IF ( ABS(X(1)*A2(1)+X(2)*A2(2)+X(3)*A2(3)) .GT. EPS ) GOTO 70
         NAFFS(IA) = 0
         GOTO 200
   70    CONTINUE
         IOP1 = ABS(IOP)
         IF ( IOP1 .EQ. 1 ) GOTO 200
         KKK = 0
         LF = LF1
         IF = IF1
         LA = LA1
   71    CONTINUE
         SG = FLOAT(ISIGN(1,NG4(IF+LA))*ISIGN(1,NG4(IF+MOD(LA,LF)+1)))
         IF ( IOP1 .EQ. 2 ) SG = -SG
         XM(1) = 0
         XM(2) = 0
         XM(3) = 0
         DO 80 I=1,LF
            II1 = NG4(IF+I)
            IF ( II1 .LE. 0 ) THEN
              JJ = NG5(2,-II1)
            ELSE
              JJ = NG5(1, II1)
            END IF
            JJ = ABS(JJ)
            CC = 1./FLOAT(LF)
            DO 75 J=1,3
               XM(J) = XM(J) + C(J,JJ)*CC
   75       CONTINUE
   80    CONTINUE
         DO 95 J=1,3
            XM(J) = XM(J)-POBS(J)
   95    CONTINUE
         IF ( SG*(XM(1)*X(1)+XM(2)*X(2)+XM(3)*X(3)) .GT. 0. ) GOTO 200
         IF ( KKK .EQ. 0 ) GOTO 100
         NAFFS(IA) = 0
         GOTO 200
  100    CONTINUE
         KKK = 1
         LF = LF2
         IF = IF2
         LA = LA2
         X(1) = A (2)*A2(3) - A (3)*A2(2)
         X(2) = A (3)*A2(1) - A (1)*A2(3)
         X(3) = A (1)*A2(2) - A (2)*A2(1)
         GOTO 71
  200 CONTINUE
      END
