      SUBROUTINE TRGEMM(M,XM,NUMNOP,GEO2,COOR4,IEB,NFB,B2,DB4,B4,IACNB,
     +                  NTAB4,NCAS,RAPORT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES EXTREMAS REELS DE L'OBJET OU DE SA DEFORME
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE INRIA 1986
C  ...................................................................
      DIMENSION M(*),XM(*),COOR4(*),B4(*)
      DIMENSION NOPO(20),NONO(20),COOR(60)
      INTEGER B2(*),GEO2(*)
      DOUBLE PRECISION DB4(*)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
  100 FORMAT(' %% ERREUR TRGEMM : NOE (GEOM) : ',I6,' NOE (B) : ',I6)
  200 FORMAT(' %% ERREUR TRGEMM : NTYP (B) : ',I6)
  300 FORMAT(' %% ERREUR TRGEMM : ND = 0 ')
      NUMBER = NUMNOP
      IMPRIM = IINFO('IMPRIMANTE')
      NDIM   = GEO2(1)
      NP     = GEO2(2)
C     ------   CALCUL DES EXTREMAS : MAILLAGE INITIAL
      XMIN = COOR4(1)
      YMIN = COOR4(2)
      IF ( NDIM .EQ. 3 ) THEN
         ZMIN = COOR4(3)
         ZMAX = ZMIN
      END IF
      XMAX = XMIN
      YMAX = YMIN
      DO 1 I=2,NP
         XMIN = MIN( XMIN , COOR4( NDIM*(I-1) + 1 ) )
         YMIN = MIN( YMIN , COOR4( NDIM*(I-1) + 2 ) )
         XMAX = MAX( XMAX , COOR4( NDIM*(I-1) + 1 ) )
         YMAX = MAX( YMAX , COOR4( NDIM*(I-1) + 2 ) )
    1 CONTINUE
      IF ( NDIM .EQ. 3 ) THEN
         DO 2 I=2,NP
            ZMIN = MIN( ZMIN , COOR4( NDIM*(I-1) + 3 ) )
            ZMAX = MAX( ZMAX , COOR4( NDIM*(I-1) + 3 ) )
    2    CONTINUE
      END IF
      IF ( IEB .EQ. 1 ) THEN
C      ------   CALCUL DES NOUVEAUX EXTREMAS : MAILLAGE DEFORME
         LONG = NDIM * NP
         CALL READRE(2,'CONB',IACNB,LONG,M,NRET)
         NTYP = B2(1)
         NOEB = B2(7)
         NDSM = B2(3)
         IF ( NP .NE. NOEB ) THEN
            WRITE (IMPRIM,100) NP,NOEB
            STOP
         END IF
         ND = B2(9)
         DO 20 I = 1 , NTAB4
           IF ( NTYP .EQ. 2 ) THEN
            READ (NFB) LE,(B4(J),J=1,LE)
           ELSE IF ( NTYP .EQ. 5 ) THEN
            READ (NFB) LE,(DB4(J),J=1,LE/2)
           ELSE
             WRITE (IMPRIM,200) NTYP
             STOP
           END IF
   20   CONTINUE
         IF ( ND .EQ. 0 ) THEN
            WRITE (IMPRIM,300)
            STOP
         END IF
C        ---   POINTS ET NOEUDS COINCIDENT :
C        VALIDITE : LES D.L. SONT DES DEPLACEMENTS
         IF ( NDSM .EQ. 1 ) NCAS = 1
C       ---   REMPLIR CONB
         JJ = NCAS
         JND = 1
         IF (NTYP .EQ. 5) THEN
           DO 4 J=1,NP
              DO 3 K=1,NDIM
                 XM(IACNB+JND-1) = DB4(JJ)
                 JJ  = JJ  + NDSM
                 JND = JND + 1
    3         CONTINUE
              JJ = JJ + (ND - NDIM) * NDSM
    4      CONTINUE
         ELSE IF (NTYP .EQ. 2) THEN
C            TYPE REEL
             DO 14 J=1,NP
               DO 13 K=1,NDIM
                  XM(IACNB+JND-1) = B4(JJ)
                  JJ  = JJ  + NDSM
                 JND = JND + 1
   13         CONTINUE
             JJ = JJ + (ND - NDIM) * NDSM
   14      CONTINUE
         ENDIF
         DO 5 J=1,LONG
            XM(IACNB+J-1) = COOR4(J) + RAPORT*XM(IACNB+J-1)
    5    CONTINUE
C        ---  LES NOUVEAUX EXTREMAS :
         IA1 = IACNB
         IA2 = IACNB + 1
         IA3 = IACNB + 2
         DO 10 I=1,NP
            XMIN = MIN ( XMIN , XM( NDIM*(I-1) + IA1 ) )
            XMAX = MAX ( XMAX , XM( NDIM*(I-1) + IA1 ) )
            YMIN = MIN ( YMIN , XM( NDIM*(I-1) + IA2 ) )
            YMAX = MAX ( YMAX , XM( NDIM*(I-1) + IA2 ) )
   10    CONTINUE
         IF ( NDIM .EQ. 3 ) THEN
            DO 11 I=1,NP
               ZMIN = MIN ( ZMIN , XM( NDIM*(I-1) + IA3 ) )
               ZMAX = MAX ( ZMAX , XM( NDIM*(I-1) + IA3 ) )
   11       CONTINUE
         END IF
      END IF
C     ------   CHARGEMENT DU COMMON :
      XMIO(NUMBER) = XMIN
      XMAO(NUMBER) = XMAX
      YMIO(NUMBER) = YMIN
      YMAO(NUMBER) = YMAX
      IF ( NDIM .EQ. 3 ) THEN
         ZMIO(NUMBER) = ZMIN
         ZMAO(NUMBER) = ZMAX
      END IF
      END
