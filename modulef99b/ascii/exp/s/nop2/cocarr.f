      SUBROUTINE COCARR(IMAX,JMAX,COORD,S,T)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : GENERER LES COORDONNEES DE TOUS LES POINTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION DD,TRAT
      DIMENSION F(4),G(4),S(*),T(*),COORD(*)
C
C   CALCUL DES COORDONNEES (S,T)  DES NOEUDS FRONTALIERS
C   ----------------------------------------------------
      N  = (IMAX-1)*JMAX
      NP = IMAX * JMAX
      S(1)    = 0.
      T(1)    = 0.
      T(N+1)  = 0.
      S(JMAX) = 0.
      DO 1 J=2,JMAX
         ME = J + N
         DO 1 I=J,ME,N
            K  = I - 1
            XX   = COORD(2*I-1) - COORD(2*K-1)
            YY   = COORD(2*I)   - COORD(2*K)
            T(I) = T(K) + SQRT( XX*XX + YY*YY )
    1 CONTINUE
      DO 2 I=2,IMAX
         L  = (I-1) * JMAX
         ME = L + 1
         NE = L + JMAX
         LE = JMAX - 1
         DO 2 J=ME,NE,LE
            K    = J - JMAX
            XX   = COORD(2*J-1) - COORD(2*K-1)
            YY   = COORD(2*J)   - COORD(2*K)
            S(J) = S(K) + SQRT( XX*XX + YY*YY )
    2 CONTINUE
      DO 3 J=1,JMAX
         T(J) = T(J) / T(JMAX)
         I    = (IMAX-1)*JMAX + J
         T(I) = T(I) / T(NP)
    3 CONTINUE
      DO 4 I=1,IMAX
         J    = (I-1)*JMAX + 1
         S(J) = S(J) / S(N+1)
         J    = I*JMAX
         S(J) = S(J) / S(NP)
    4 CONTINUE
      CALL AZEROR(JMAX,1,1,S)
      DO 5 I=1,IMAX
         T( (I-1)*JMAX+1 ) = 0.
    5 CONTINUE
      NE = JMAX - 1
      DO 6 J=1,NE
         S(N+J)=1.
    6 CONTINUE
      ME = IMAX - 1
      DO 7 I=1,ME
         T( (I-1)*JMAX+JMAX ) = 1.
    7 CONTINUE
C
C  CALCUL DES COORDONNEES S ET T DES NOEUDS INTERNES
C  -------------------------------------------------
      DO 15 I=2,ME
         DO 15 J=2,NE
            DELT=T(N+J)-T(J)
            K=(I-1)*JMAX+J
            L=(I-1)*JMAX+1
            DELS=S(L+JMAX-1)-S(L)
            DD=1.-DELS*DELT
            T(K)=(S(L)*DELT+T(J))/DD
            S(K)=(T(J)*DELS+S(L))/DD
            DO 8 M=1,4
               F(M)=0.
               G(M)=0.
    8       CONTINUE
            ID=1
            DO 11 M=3,4
               L=(ID-1)*JMAX
               DO 9 JA=1,JMAX
                  JJ=JA
                  IF(T(L+JA).GE.T(K))  GO  TO 10
    9          CONTINUE
   10          CONTINUE
               JA=L+JJ
               TRAT=(T(K)-T(JA-1))/(T(JA)-T(JA-1))
               JJJ=2*JA
               F(M)=(COORD(JJJ-1)-COORD(JJJ-3))*TRAT+COORD(JJJ-3)
               G(M)=(COORD(JJJ)-COORD(JJJ-2))*TRAT+COORD(JJJ-2)
               ID=IMAX
   11       CONTINUE
            ID=1
            DO 14 M=1,2
               DO 12 JA=1,IMAX
                  JJ=JA
                  IF(S((JA-1)*JMAX+ID).GE.S(K))GO TO 13
   12          CONTINUE
   13          L=(JJ-1)*JMAX+ID
               JA=L-JMAX
               TRAT=(S(K)-S(JA))/(S(L)-S(JA))
               F(M)=(COORD(2*L-1)-COORD(2*JA-1))*TRAT+COORD(2*JA-1)
               G(M)=(COORD(2*L)-COORD(2*JA))*TRAT+COORD(2*JA)
               ID=JMAX
   14       CONTINUE
            COORD(2*K-1)=(1.-T(K))*F(1)+T(K)*F(2)+(1.-S(K))*F(3) +
     +                   S(K)*F(4)-COORD(1)*(1.-T(K))*(1.-S(K)) -
     +                   COORD(2*JMAX-1)*(1.-S(K))*T(K) -
     +                   COORD(2*(N+1)-1)*S(K)*(1.-T(K)) -
     +                   COORD(2*NP-1)*S(K)*T(K)
            COORD(2*K)=(1.-T(K))*G(1)+T(K)*G(2)+(1.-S(K))*G(3) +
     +                 S(K)*G(4)-COORD(2)*(1.-T(K))*(1.-S(K)) -
     +                 COORD(2*JMAX)*(1.-S(K))*T(K)-COORD(2*(N+1))
     +                 *S(K)*(1.-T(K))-COORD(2*NP)*S(K)*T(K)
   15 CONTINUE
      END
