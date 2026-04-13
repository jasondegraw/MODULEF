      SUBROUTINE AIGMOV(NE,NP,LISTE,LONG,P,SIMP,ELEM,VOIS,COOR,ANGL,
     +                  IOPT,IRET,NEMAX)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : BOUGER LE POINT P
C   ---   POUR AMELIORER LES ANGLES.
C   INPUT  : NE,NP,SIMP,ELEM,VOIS,COOR,ANGL
C   OUTPUT : IRET : 1 SI OK, 0 SINON (ON N'A RIEN FAIT DANS CE CAS)
C            ELEM,SIMP,VOIS,ANGL
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.L. GEORGE INRIA 1990
C   .................................................................
      INTEGER  ELEM(7,NEMAX),SIMP(3,NEMAX),VOIS(3,NEMAX),LISTE(LONG)
      REAL COOR(2,*),ANGL(3,NEMAX),PI,PISUR2
C
      INTEGER P
      REAL XOPT(2),XAR(2),P1(2),P2(2),V(2),NORM
      INTEGER  NFACE(2,3)
      DATA NFACE/ 2,3,  3,1,  1,2/
C
      PI     = 3.141593
      PISUR2 = PI/2.
      IRET = 0
      NDSDE = ELEM(1,LISTE(1)) 
      DO 1 J=2,LONG
         IEL = LISTE(J)
         NDSDE1 = ELEM(1,IEL)
         IF ( NDSDE1 .NE. NDSDE ) THEN
            RETURN
         END IF
    1 CONTINUE
C
      XAR(1) = 0.
      XAR(2) = 0.
      IF ( IOPT .EQ. -1 ) THEN
         NBINIT = 0
      ELSE
         NBINIT = IOPT
      END IF
      BETINI = 0.
      DO 2 I=1,LONG
         IEL = LISTE(I)
         IF ( IOPT .EQ. -1 ) THEN
            CALL KALANG(COOR,SIMP(1,IEL),ANGL(1,IEL))
            DO 21 J=1,3
               BETINI = MAX(BETINI,ANGL(J,IEL))
               IF ( ANGL(J,IEL) .GE. PISUR2 ) THEN
                  NBINIT = NBINIT + 1
               END IF
   21       CONTINUE
         END IF
         IPOS = 0
         DO 3 J=1,3
            IF ( P .EQ. SIMP(J,IEL) ) IPOS = J
    3    CONTINUE
         I1 = SIMP(NFACE(1,IPOS),IEL)
         I2 = SIMP(NFACE(2,IPOS),IEL)
         P1(1) = COOR(1,I1)
         P1(2) = COOR(2,I1)
         P2(1) = COOR(1,I2)
         P2(2) = COOR(2,I2)
         DO 4 J=1,2
            V(J) = P2(J) - P1(J)
    4    CONTINUE
         NORM = SQRT(V(1)**2 + V(2)**2)
         COSI =   V(1) / NORM
         SINI = - V(2) / NORM
         RAY  = NORM / 2.
         XX =   - RAY * SINI  + 0.5 * ( P1(1) + P2(1) )
         YY =     RAY * COSI  + 0.5 * ( P1(2) + P2(2) )
         XAR(1) = XAR(1) + XX
         XAR(2) = XAR(2) + YY
    2 CONTINUE
      XOPT(1) = XAR(1) / LONG
      XOPT(2) = XAR(2) / LONG
C
      C1 = COOR(1,P)
      C2 = COOR(2,P)
      COOR(1,P) = XOPT(1)
      COOR(2,P) = XOPT(2)
C
      NBFIN = 0
      BETA = 0.
      DO 10 I=1,LONG
         IEL = LISTE(I)
         CALL KALANG(COOR,SIMP(1,IEL),ANGL(1,IEL))
         DO 11 J=1,3
            BETA = MAX(BETA,ANGL(J,IEL))
            IF ( ANGL(J,IEL) .GE. PISUR2 ) THEN
               NBFIN = NBFIN + 1
            END IF
   11    CONTINUE
   10 CONTINUE
      IF ( IOPT .NE. - 1 ) THEN
         IF ( NBFIN .GT. NBINIT ) THEN
            COOR(1,P) = C1
            COOR(2,P) = C2
            DO 12 I=1,LONG
               IEL = LISTE(I)
               CALL KALANG(COOR,SIMP(1,IEL),ANGL(1,IEL))
   12       CONTINUE
            RETURN
         END IF
      END IF
      IF ( IOPT .EQ. - 1 ) THEN
         IF ( BETA .GT. BETINI .AND. NBFIN .GT. NBINIT ) THEN
            COOR(1,P) = C1
            COOR(2,P) = C2
            DO 13 I=1,LONG
               IEL = LISTE(I)
               CALL KALANG(COOR,SIMP(1,IEL),ANGL(1,IEL))
   13       CONTINUE
            RETURN
         END IF
         IF ( NBFIN .GT. NBINIT ) THEN
            COOR(1,P) = C1
            COOR(2,P) = C2
            DO 14 I=1,LONG
               IEL = LISTE(I)
               CALL KALANG(COOR,SIMP(1,IEL),ANGL(1,IEL))
   14       CONTINUE
            RETURN
         END IF
      END IF
      IRET = 1
      END
