      SUBROUTINE TRNOMM(M,XM,NUMNOP,NOP2,COOR4,NOP5,IEB,NFB,B2,DB4,
     +                  B4,IACNB,NTAB4,NCAS,RAPORT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES EXTREMAS REELS DE L'OBJET OU DE SA DEFORME
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE INRIA 1986
C  ...................................................................
      DIMENSION M(*),XM(*),COOR4(*),NOP5(*),B4(*)
      DIMENSION NOPO(20),NONO(20),COOR(60)
      INTEGER B2(*),NOP2(*)
      DOUBLE PRECISION DB4(*)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
  100 FORMAT(' %% ERREUR TRNOMM : NOE (NOPO) : ',I6,' NOE (B) : ',I6)
  200 FORMAT(' %% ERREUR TRNOMM : NTYP (B) : ',I6)
  300 FORMAT(' %% ERREUR TRNOMM : ND = 0 ')
      NUMBER = NUMNOP
      IMPRIM = IINFO('IMPRIMANTE')
      NDIM   = NOP2(1)
      NCOPNP = NOP2(4)
      NE     = NOP2(5)
      NOE    = NOP2(15)
      NP     = NOP2(22)
C     ------   CALCUL DES EXTREMAS : MAILLAGE INITIAL
      XMIN = COOR4(1)
      YMIN = COOR4(2)
      XMAX = XMIN
      YMAX = YMIN
      DO 1 I=2,NP
         XMIN = MIN( XMIN , COOR4( NDIM*(I-1) + 1 ) )
         YMIN = MIN( YMIN , COOR4( NDIM*(I-1) + 2 ) )
         XMAX = MAX( XMAX , COOR4( NDIM*(I-1) + 1 ) )
         YMAX = MAX( YMAX , COOR4( NDIM*(I-1) + 2 ) )
    1 CONTINUE
      IF ( IEB .EQ. 1 ) THEN
C      ------   CALCUL DES NOUVEAUX EXTREMAS : MAILLAGE DEFORME
         LONG = NDIM * NP
         CALL READRE(2,'CONB',IACNB,LONG,M,NRET)
         NTYP = B2(1)
         NOEB = B2(7)
         NDSM = B2(3)
         IF ( NOE .NE. NOEB ) THEN
            WRITE (IMPRIM,100) NOE,NOEB
            STOP
         END IF
         ND = B2(9)
C         NP1 = NOE + 1    OPTIM
         DO 20 I  = 1 , NTAB4
C
C         ON VA LIRE LE TABLEAU NTAB4
            IF ( NTYP .EQ. 2 ) THEN
              READ (NFB) LE,(B4(J),J=1,LE)
           ELSE IF ( NTYP .EQ. 5 ) THEN
             READ (NFB) LE,(DB4(J),J=1,LE/2)
           ELSE
             WRITE (IMPRIM,200) NTYP
             STOP
           END IF
   20    CONTINUE
         IF ( ND .EQ. 0 ) THEN
            WRITE (IMPRIM,300)
            STOP
         END IF
         IF ( NDSM .EQ. 1 ) NCAS = 1
         IF ( NCOPNP .EQ. 1 ) THEN
C           ---   POINTS ET NOEUDS COINCIDENT :
C           VALIDITE : LES D.L. SONT DES DEPLACEMENTS
C          ---   REMPLIR CONB
            JJ = NCAS
            JND = 1
            IF (NTYP .EQ. 5) THEN
              DO 4 J=1,NOE
                 DO 3 K=1,NDIM
                    XM(IACNB+JND-1) = DB4(JJ)
                    JJ  = JJ  + NDSM
                    JND = JND + 1
    3             CONTINUE
                  JJ = JJ + (ND - NDIM) * NDSM
    4          CONTINUE
               ELSE IF (NTYP .EQ. 2) THEN
C               TYPE REEL
                  DO 14 J=1,NOE
                    DO 13 K=1,NDIM
                       XM(IACNB+JND-1) = B4(JJ)
                       JJ  = JJ  + NDSM
                       JND = JND + 1
   13                CONTINUE
                     JJ = JJ + (ND - NDIM) * NDSM
   14             CONTINUE
                ELSE
                  WRITE(IMPRIM,200) NTYP
                  STOP
                ENDIF
            DO 5 J=1,LONG
               XM(IACNB+J-1) = COOR4(J) + RAPORT*XM(IACNB+J-1)
    5       CONTINUE
         ELSE
C            ---   POINTS ET NOEUDS NE COINCIDENT PAS :
            LONG = NP
            CALL READRE(1,'FLAG',IAFL,LONG,M,NRET)
            DO 6 I=1,LONG
               M(IAFL+I-1) = 0
    6       CONTINUE
            IA5 = 1
            IF (NTYP .EQ. 5) THEN
              DO 9 I=1,NE
                 CALL CLNO5C(NDIM,NCOPNP,NOP5,IA5,NCGE,NDSDE,NNO,NONO,
     +                      NPO,NOPO,COOR4,COOR)
                DO 8 K=1,NPO
                   IPOI = NOPO(K)
                   KFLAG = M(IAFL + IPOI - 1 )
                   IF ( KFLAG .NE. 1 ) THEN
                      INOE = NONO(K)
                      INOEB = 1 + NCAS + ND * NDSM * (INOE-1) - 1
                      IAC = NDIM * ( IPOI - 1 )
                      IA = IACNB + IAC
                      DO 7 J=1,NDIM
                         VALB  = DB4( INOEB + NDSM * (J - 1 ) )
                         XM(IA+J-1) = COOR4(IAC+J) + RAPORT * VALB
    7                 CONTINUE
                      M(IAFL + IPOI - 1 ) = 1
                   END IF
    8           CONTINUE
    9        CONTINUE
           ELSE IF(NTYP .EQ. 2) THEN
             DO 19 I=1,NE
               CALL CLNO5C(NDIM,NCOPNP,NOP5,IA5,NCGE,NDSDE,NNO,NONO,
     +                      NPO,NOPO,COOR4,COOR)
               DO 18 K=1,NPO
                   IPOI = NOPO(K)
                   KFLAG = M(IAFL + IPOI - 1 )
                   IF ( KFLAG .NE. 1 ) THEN
                       INOE = NONO(K)
                       INOEB = 1+ NCAS + ND * NDSM * (INOE-1) -1
                       IAC = NDIM * ( IPOI - 1 )
                       IA = IACNB + IAC
                       DO 17 J=1,NDIM
                          VALB  = B4( INOEB + NDSM * (J - 1 ) )
                          XM(IA+J-1) = COOR4(IAC+J) + RAPORT * VALB
   17                  CONTINUE
                       M(IAFL + IPOI - 1 ) = 1
                    END IF
   18            CONTINUE
   19         CONTINUE
            ENDIF
            CALL TUER('FLAG',M)
         END IF
C        ---  LES NOUVEAUX EXTREMAS :
         IA1 = IACNB
         IA2 = IACNB + 1
         DO 10 I=1,NP
            XMIN = MIN ( XMIN , XM( NDIM*(I-1) + IA1 ) )
            XMAX = MAX ( XMAX , XM( NDIM*(I-1) + IA1 ) )
            YMIN = MIN ( YMIN , XM( NDIM*(I-1) + IA2 ) )
            YMAX = MAX ( YMAX , XM( NDIM*(I-1) + IA2 ) )
   10    CONTINUE
      END IF
C     ------   CHARGEMENT DU COMMON :
      XMIO(NUMBER) = XMIN
      XMAO(NUMBER) = XMAX
      YMIO(NUMBER) = YMIN
      YMAO(NUMBER) = YMAX
      END
