      SUBROUTINE TUYAU(NE,IA1,IA2,DEPART,VOIS,SIMP,PT,IEL1,IEL2,IER)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CHERCHER IEL1 ET IEL2 LES 2 PREMIERS ELEMENTS DU TUYAU
C     ---   FORME PAR (IA1,IA2).
C     OUT : IEL1 ET IEL2
C           IER = 0 OK, 1 TUYAU VIDE (I.E. FINI), - 1 ERREUR.
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : P.L. GEORGE INRIA  1991   (MODIFIE 1994)
C     ...............................................................
      INTEGER DEPART,SIMP(3,*),VOIS(3,*)
      INTEGER  IS(3),IV(3),ISV(3,3),IPOS,JPOS,PERMU(3,3),ESSAI
      REAL PT(2,*)
      DATA PERMU/ 1,2,3,  2,3,1,  3,1,2/
C
      IER = -1
      IEL = DEPART  
      ESSAI = 0  
C
    1 CONTINUE  
      ESSAI = ESSAI + 1 
      IF ( ESSAI .GT. NE ) THEN  
         IER = -1
         RETURN
      END IF
      IPOS = 0
      DO 3 I = 1,3
         IF ( SIMP(I,IEL) .EQ. IA1 ) THEN
            IPOS = I
         ENDIF
    3 CONTINUE
      IF ( IPOS .NE. 0 ) THEN
C     -------------------------
C     --- TUYAU IA1 ----> IA2 :
C     -------------------------
         DO 4 I=1,3
            IS(I) = SIMP(PERMU(I,IPOS),IEL) 
            IF ( IS(I) .EQ. IA2 ) THEN 
               IER = 1
               RETURN
            END IF
            IV(I) = VOIS(PERMU(I,IPOS),IEL)
    4    CONTINUE
         CALL TRISUR(PT(1,IS(1)),PT(1,IS(2)),PT(1,IA2),VOL1)
         CALL TRISUR(PT(1,IS(2)),PT(1,IS(3)),PT(1,IA2),VOL2)
         CALL TRISUR(PT(1,IS(3)),PT(1,IS(1)),PT(1,IA2),VOL3)
C        --- BILAN ---  
         IF ( VOL1 .GT. 0. .AND. VOL3 .GT. 0.
     +                     .AND. VOL2 .LE. 0. ) THEN
            IEL1 = IEL
            IEL2 = IV(1)
            IER = 0
            GO TO 10
         END IF
         IF ( VOL1 .LE.  0. ) THEN
            IEL =  IV(3)
            GO TO 1
         END IF
         IF ( VOL3 .LE.  0. ) THEN
            IEL =  IV(2)
            GO TO 1
         END IF
      ELSE
    2    CONTINUE
         JPOS = 0
         DO 5 I = 1,3
            IF ( SIMP(I,IEL) .EQ. IA2 ) THEN
               JPOS = I
            ENDIF
   5     CONTINUE
         IF ( JPOS .NE. 0 ) THEN
C        -------------------------
C        --- TUYAU IA2 ----> IA1 :
C        -------------------------
            DO 6 I=1,3
               IS(I) = SIMP(PERMU(I,JPOS),IEL)
               IV(I) = VOIS(PERMU(I,JPOS),IEL)
    6       CONTINUE
            CALL TRISUR(PT(1,IS(1)),PT(1,IS(2)),PT(1,IA1),VOL1)
            CALL TRISUR(PT(1,IS(2)),PT(1,IS(3)),PT(1,IA1),VOL2)
            CALL TRISUR(PT(1,IS(3)),PT(1,IS(1)),PT(1,IA1),VOL3)
C        --- BILAN ---
            IF ( VOL1 .GT. 0. .AND. VOL3 .GT. 0.
     +                        .AND. VOL2 .LE. 0 ) THEN
               IEL1 = IEL
               IEL2 = IV(1)
               IER = 0
               GO TO 10
            END IF
            IF ( VOL1 .LE.  0. ) THEN
               IEL =  IV(3)
               GO TO 2
            END IF
            IF ( VOL3 .LE.  0. ) THEN
               IEL =  IV(2)
               GO TO 2
            END IF
         ELSE
C           PROBLEME RECHERCHE DEPART TUYAU (IMPOSSIBLE EN PRINCIPE)
            CALL ARRET(1)
         END IF
      END IF
C
   10 CONTINUE
      ICOUNT = 0
      JCOUNT = 0
      DO 20 I=1,3
         ISOM  = SIMP(I,IEL1)
         IF ( ISOM .EQ. IA1  .OR. ISOM .EQ. IA2 ) THEN
            ICOUNT = ICOUNT + 1
         ENDIF
            ISOM  = SIMP(I,IEL2)
         IF ( ISOM .EQ. IA1  .OR. ISOM .EQ. IA2 ) THEN
            JCOUNT = JCOUNT + 1
         ENDIF
  20   CONTINUE
      IF ( ICOUNT+JCOUNT .EQ. 4 ) THEN
         IER = 1
      END IF
      END
