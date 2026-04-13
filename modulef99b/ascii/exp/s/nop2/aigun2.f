      SUBROUTINE AIGUN2(NE,NP,NTRI,NEF,SIMP,VOIS,ELEM,NOP2,NOP5,
     +                  INTERN,IFRO,POINT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  CONVERTIR LA S.D. INTERNE EN S.D. NOPO
C  ---      ET CREER LE TABLEAU ASSOCIE  ET COMPACTER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE
C  ...................................................................
      INTEGER SIMP(3,*),VOIS(3,*),ELEM(7,*)
      INTEGER NOP2(*),NOP5(*),IFRO(*),POINT(*)
      INTEGER LISTE(100)
      LOGICAL INTERN(*)
      INTEGER LPGDN,S(3),SMAX,AMAX,VMAX
C     --------------------------------------
C     ------  REMPLIR IFRO (DEBUT)    ------
C     --------------------------------------
      LONMAX = 100
      NMAX   = 0
      DO 1 I=1,NP
         POINT(I) = 0
         IEL = IFRO(I)
         IF ( IEL .EQ. 0 ) GO TO 1
         LISTE(1) = IEL
         CALL TASPOI(SIMP,NE,VOIS,I,LISTE,LONG,LONMAX)
         NMAX = MAX(NMAX,LONG+1)
    1 CONTINUE
      IFRO(1) = NMAX
C     --------------------------------------
C     ------   METTRE A JOUR NOP2     ------
C     --------------------------------------
      NOP2(14) = NEF
      NOP2(15) = NP
      NOP2(22) = NP
      NEN   = 0
      NTRI  = 0
      LPGDN = 0
C     -------------------------------------------------
C     ------   REMPLIR  NOP5  ET IFRO (FIN)      ------
C     -------------------------------------------------
      IA     = 1
      NUMERO = 0
      DO 10 I=1,NE
         IEX = SIMP(1,I)
         IF ( IEX .LE. 0 ) THEN
            GO TO 10
         END IF
         NOP5(IA) = 3
         NTRI = NTRI + 1
         NEN  = NEN + 1
         IA = IA + 1
C         NMAE  = 0
         INING = -100
         IA1 = IA
         IA = IA + 1
         NOP5(IA) = ELEM(1,I)
         IA = IA + 1
         NOP5(IA) = 3
         IA = IA + 1
         DO 2 J=1,3
            IP = SIMP(J,I)
            IF ( POINT(IP) .EQ. 0 ) THEN
               NUMERO = NUMERO + 1
               POINT(IP) = NUMERO
               S(J)      = NUMERO
            ELSE
               S(J) = POINT(IP)
            END IF
            IF ( INTERN(IP) ) IFRO(S(J)+1) = 0
            NOP5(IA) = S(J)
            IA = IA + 1
    2    CONTINUE
         SMAX  = MAX(ABS(S(1)-S(2)),ABS(S(1)-S(3)),ABS(S(2)-S(3)))
         LPGDN = MAX(LPGDN,SMAX)
         AMAX = 0
         DO 3 J=2,4
            IF ( ELEM(J,I) .NE. 0 ) AMAX = AMAX + 1
    3    CONTINUE
         IF ( AMAX .NE. 0 ) THEN
            NMAE  = 7
            INING = 2
         ELSE
            VMAX = 0
            DO 4 J=5,7
               IF ( ELEM(J,I) .NE. 0 ) VMAX = VMAX + 1
    4       CONTINUE
            IF ( VMAX .NE. 0 ) THEN
               NMAE  = 4
               INING = 3
            ELSE
               NMAE = 0
            END IF
         END IF
         IF ( NMAE .NE. 0 ) THEN
            NOP5(IA) = INING
            IA = IA + 1
            IF ( INING .EQ. 2 ) THEN
               NOP5(IA) = ELEM(4,I)
               IA = IA + 1
               NOP5(IA) = ELEM(2,I)
               IA = IA + 1
               NOP5(IA) = ELEM(3,I)
               IA = IA + 1
            END IF
            DO 5 J=5,7
               NOP5(IA) = ELEM(J,I)
               IFRO(S(J-4)+1) = ELEM(J,I)
               IA = IA + 1
    5       CONTINUE
         END IF
         NOP5(IA1) = NMAE
   10 CONTINUE
C
      LNOP5    = IA - 1
      NE       = NEN
      NP       = NUMERO
      NOP2(5)  = NE
      NOP2(8)  = NTRI
      NOP2(15) = NP
      NOP2(22) = NP
      NOP2(24) = LPGDN  + 1
      NOP2(26) = LNOP5
      END
