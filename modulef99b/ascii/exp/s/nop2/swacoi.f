      SUBROUTINE SWACOI(IEL1,IEL2,SIMP,VOIS,PT,IA1,IA2,IER)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : SIMULER LE SWAP ET LE FAIRE SI OK .
C     ---   I.E. TIRER IA1-IA2 ENTRE LES ELEMENTS IEL1 IEL2
C     OUT : IER = -1 RIEN NE MARCHE, 1 SWAP OK ET 0 (IA1,IA2) EXISTE
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : P.L. GEORGE INRIA  1993  (CF. SUBROUTINE SWAPAR)
C     ...............................................................
      INTEGER SIMP(3,*),VOIS(3,*)
      INTEGER  IS(3,2),IV(3,2),IPOS,JPOS,PERMU(3,3)
      REAL PT(2,*)
      DATA PERMU/ 1,2,3,  2,3,1,  3,1,2/
C
      IER = -1 
      RAP =  0.2
C
      IPOS = 0
      DO 1 I=1,3
         ISOM = SIMP(I,IEL1)
         IF ( ISOM .EQ. IA1  .OR. ISOM .EQ. IA2 ) THEN
            IPOS = I
         ENDIF
    1 CONTINUE
C
      IF ( IPOS .NE. 0 ) THEN
         DO 2 I=1,3
            IS(I,1) = SIMP(PERMU(I,IPOS),IEL1)
            IV(I,1) = VOIS(PERMU(I,IPOS),IEL1)
    2    CONTINUE
         JPOS = 0
         DO 3 I=1,3
            IVOI = VOIS(I,IEL2)
            IF ( IVOI .EQ. IEL1 ) THEN
               JPOS = I
            ENDIF
    3    CONTINUE
         IF ( JPOS .NE. 0 ) THEN 
C           ---   ETAT INITIAL :
            CALL MESELE(PT,SIMP,IEL1,QUAL1,SURFA1,IRET) 
            CALL MESELE(PT,SIMP,IEL2,QUAL2,SURFA2,IRET) 
            QUALII = MIN(QUAL1,QUAL2)
            DO 4 I=1,3
               IS(I,2) = SIMP(PERMU(I,JPOS),IEL2)
               IV(I,2) = VOIS(PERMU(I,JPOS),IEL2)
    4       CONTINUE
            SIMP(1,IEL1) = IS(1,1)
            SIMP(2,IEL1) = IS(2,1)
            SIMP(3,IEL1) = IS(1,2) 
            CALL MESELE(PT,SIMP,IEL1,QUAL1,SURFA1,IRET)  
            IF ( IRET .NE. 0 ) THEN  
               DO 41 I=1,3
                  SIMP(I,IEL1) = IS(I,1)
                  VOIS(I,IEL1) = IV(I,1)
   41          CONTINUE  
               RETURN
            END IF
C
            SIMP(1,IEL2) = IS(1,2)
            SIMP(2,IEL2) = IS(2,2)
            SIMP(3,IEL2) = IS(1,1)
            CALL MESELE(PT,SIMP,IEL2,QUAL2,SURFA2,IRET) 
            IF ( IRET .NE. 0 ) THEN  
               DO 42 I=1,3
                  SIMP(I,IEL2) = IS(I,2)
                  VOIS(I,IEL2) = IV(I,2)
                  SIMP(I,IEL1) = IS(I,1)
                  VOIS(I,IEL1) = IV(I,1)
   42          CONTINUE
               RETURN
            END IF
C        
            QUALFI = MIN(QUAL1,QUAL2)
            IF ( QUALFI .GE. RAP * QUALII ) THEN  
               VOIS(1,IEL1) = IV(2,2)
               VOIS(2,IEL1) = IEL2
               VOIS(3,IEL1) = IV(3,1)
               VOIS(1,IEL2) = IV(2,1)
               VOIS(2,IEL2) = IEL1
               VOIS(3,IEL2) = IV(3,2)
C
               IV1 = IV(2,1)
               IF ( IV1 .NE. 0 ) THEN
                  DO 5 I=1,3
                     IF ( VOIS(I,IV1) .EQ. IEL1 ) THEN
                        VOIS(I,IV1) = IEL2
                     ENDIF
    5             CONTINUE
               END IF
               IV1 = IV(2,2)
               IF ( IV1 .NE. 0 ) THEN
                  DO 6 I=1,3
                     IF ( VOIS(I,IV1) .EQ. IEL2 ) THEN
                        VOIS(I,IV1) = IEL1
                     ENDIF
    6             CONTINUE
               ENDIF
C
               ICOUNT = 0
               JCOUNT = 0
               DO 7 I=1,3
                  ISOM  = SIMP(I,IEL1)
                  IF ( ISOM .EQ. IA1  .OR. ISOM .EQ. IA2 ) THEN
                     ICOUNT = ICOUNT + 1
                  ENDIF
                  ISOM  = SIMP(I,IEL2)
                  IF ( ISOM .EQ. IA1  .OR. ISOM .EQ. IA2 ) THEN
                     JCOUNT = JCOUNT + 1
                  ENDIF
    7          CONTINUE
               IF ( ICOUNT+JCOUNT .EQ. 4 ) THEN
                  IER = 0
               END IF
            ELSE
CCCC               PRINT *,' ON NE SWAPP PAS CAR ',QUALFI,QUALII
               DO 71 I=1,3
                  SIMP(I,IEL1) = IS(I,1)
                  VOIS(I,IEL1) = IV(I,1)
                  SIMP(I,IEL2) = IS(I,2)
                  VOIS(I,IEL2) = IV(I,2)
   71          CONTINUE
            END IF
         ENDIF
      ENDIF
      END
