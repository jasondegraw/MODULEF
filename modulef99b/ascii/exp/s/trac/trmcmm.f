      SUBROUTINE TRMCMM(M,XM,NUMESD,MAI2,MAI3,MAI5,MAI6,MAI7,MAI8,MAIB,
     +         MAIC,MAID,MAIE,MAIG,MAIJ,MAIK,COOR4,MAIL,IEB,NFB,B2,
     +         B4,DB4,IACNB,IACONO,
     +         TYN2,TYN4,TYN5,TYN7)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES EXTREMAS REELS DE L'OBJET OU DE SA DEFORME
C  ---
C  IN : IEB = 0 PAS DE B , 1 : DEFORME , 2 : ISO , 3 : VIT. , 4 : COUPE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE B.MULLER INRIA 1986
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER (NCOUP = 7)
      DIMENSION M(*),XM(*),COOR4(*),B4(*)
      DIMENSION NOPO(20),NONO(20),COOR(60)
      INTEGER B2(*),MAI2(*),MAI3(*),MAIC(*),MAIL(*),MAI5(*),MAI6(*),
     +        MAI7(*),MAI8(*),MAIE(*),MAIB(*),MAID(*),MAIG(*),MAIJ(*),
     +        TYN2(*),TYN4(*),TYN5(*),TYN7(*)
      REAL MAIK(*)
      DOUBLE PRECISION DB4(*)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
      COMMON/ COUPES /IDFCOU,NBCOUP,NTYCOU(NCOUP),COUMIN(NCOUP),
     +        COUMAX(NCOUP),NDLCOU(NCOUP),COUPMI(NCOUP),COUPMA(NCOUP)
  100 FORMAT(' %% ERREUR TRMCMM : NOE (MAIL) : ',I6,' NOE (B) : ',I6)   #F
  200 FORMAT(' %% ERREUR TRMCMM : NTYP (B) : ',I6)                      #F
  300 FORMAT(' %% ERREUR TRMCMM : TYPE D''ELEMENT NUMERO ',I6,          #F
     +' LES POINTS NE SONT PAS DES NOEUDS STOP')                        #F
  400 FORMAT(' %% ERREUR TRMCMM : NOPFI =  ',I6,' CAS NON TRAITE')      #F
C
C 100 FORMAT(' %% ERROR TRMCMM : NOE (MAIL) : ',I6,' NOE (B) : ',I6)    #GB
C 200 FORMAT(' %% ERROR TRMCMM : NTYP (B) : ',I6)                       #GB
C 300 FORMAT(' %% ERROR TRMCMM : TYPE Of ELEMENT NUMBER ',I6,           #GB
C    +' POINTS ARE NOT NODES STOP')                                     #GB
C 400 FORMAT(' %% ERROR TRMCMM : NOPFI =  ',I6,' CAS NON TRAITE')       #GB
C
      IACONO = 1
      NUMBER = NUMESD
      IMPRIM = IINFO('IMPRIMANTE')
      NDIM   = MAI2(1)
      NE     = MAI3(1)
      NOE    = MAI3(2)
      NP     = MAI3(3)
      NNPO   = NP
      IF (NDIM .EQ. 3) NNPO = NOE
C     ------   CALCUL DES EXTREMAS : MAILLAGE INITIAL
      XMIN = COOR4(1)
      YMIN = COOR4(2)
      ZMIN = COOR4(3)
      XMAX = XMIN
      YMAX = YMIN
      ZMAX = ZMIN
      DO 1 I=2,NNPO
         XMIN = MIN( XMIN , COOR4( NDIM*(I-1) + 1 ) )
         YMIN = MIN( YMIN , COOR4( NDIM*(I-1) + 2 ) )
         XMAX = MAX( XMAX , COOR4( NDIM*(I-1) + 1 ) )
         YMAX = MAX( YMAX , COOR4( NDIM*(I-1) + 2 ) )
    1 CONTINUE
      IF ( NDIM .EQ. 3 ) THEN
         DO 2 I=2,NNPO
            ZMIN = MIN( ZMIN , COOR4( NDIM*(I-1) + 3 ) )
            ZMAX = MAX( ZMAX , COOR4( NDIM*(I-1) + 3 ) )
    2    CONTINUE
      END IF
C     ---   PRESENCE ET EXPLOITATION D'UNE S.D. B :
      IF ( IEB .NE. 0 ) THEN
         NTYP = B2(1)
         NOEB = B2(7)
         NDSM = B2(3)
         IF ( NOE .NE. NOEB ) THEN
            WRITE (IMPRIM,100) NOE,NOEB
            STOP
         END IF
         ND = B2(9)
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
         IF ( NDSM .EQ. 1 ) NDSMT = 1
         IF ( IEB .EQ. 1 ) THEN
C           ---  MAIL COOR ET DEFORME : CALCUL DES NOUVEAUX EXTREMA
            LONG = NDIM * NNPO
            CALL READRE(2,'CONB',IACNB,LONG,M,NRET)
C    CREATION DU TABLEAU MAILLAGE + RAPORT* DEFORME
            IF (NDIM .EQ. 2) THEN
              CALL TRMCND(M,MAI2,MAI3,MAI5,MAI6,MAI7,MAIC,
     +        MAID,MAIE,MAIG,MAIJ,MAIK,MAIL,B4,DB4,COOR4,XM(IACNB),
     +        RAPORT,NTYP,NDSM,NDSMT)
            ELSE
              CALL TRCND3(M,TYN2,TYN4,TYN5,TYN7,
     +                    MAI2,MAIC,MAID,MAIE,MAIK,MAIL,
     +                    COOR4,B4,DB4,XM(IACNB),RAPORT,NTYP,NDSM,NDSMT)
            ENDIF
C           ---  LES NOUVEAUX EXTREMAS :
            IA1 = IACNB
            IA2 = IACNB + 1
            IA3 = IACNB + 2
            DO 10 I=1,NNPO
               XMIN = MIN ( XMIN , XM( NDIM*(I-1) + IA1 ) )
               XMAX = MAX ( XMAX , XM( NDIM*(I-1) + IA1 ) )
               YMIN = MIN ( YMIN , XM( NDIM*(I-1) + IA2 ) )
               YMAX = MAX ( YMAX , XM( NDIM*(I-1) + IA2 ) )
   10       CONTINUE
            IF ( NDIM .EQ. 3 ) THEN
               DO 11 I=1,NNPO
                  ZMIN = MIN ( ZMIN , XM( NDIM*(I-1) + IA3 ) )
                  ZMAX = MAX ( ZMAX , XM( NDIM*(I-1) + IA3 ) )
   11          CONTINUE
            ENDIF
         ELSE IF ( IEB .EQ. 2 ) THEN
C           ---  MAIL COOR ET ISOVALEURS : CALCUL DES EXTREMA
             LONG = NOEB
             CALL READRE(2,'COIS',IACNB,LONG,M,NRET)
C         LES D.L SONT NON CONSTANTS
             IF (NDIM .EQ. 2) THEN
              CALL TRMNDT(M,MAI2,MAI3,MAI5,MAI6,MAI7,MAI8,MAIC,MAID,
     +        MAIE,MAIG,MAIJ,MAIK,MAIL,COOR4,B4,DB4,XM(IACNB),NTYP,NDT,
     +          NDSM,NDSMT,VMIN,VMAX)
            ELSE
              CALL TRNDT3(M,TYN2,TYN4,TYN5,TYN7,
     +                    MAI2,MAIC,MAID,MAIE,MAIK,MAIL,
     +                    COOR4,B4,DB4,XM(IACNB),NTYP,NDT,
     +                    NDSM,NDSMT,VMIN,VMAX)
            ENDIF
            VALMIN = VMIN
            VALMAX = VMAX
         ELSE IF ( ABS(IEB) .EQ. 3 ) THEN
C           ---  MAIL COOR ET VITESSES : CALCUL DU MAX DU MODULE
           LONG1 = NOEB * NDIM
           CALL READRE(2,'COVI',IACNB,LONG1,M,NRET)
           CALL READRE(2,'NOVI',IACONO,LONG1,M,NRET)
           NCOPNP = MAI2(8)
           IF (NCOPNP .EQ. 1) THEN
C  NOEUDS ET POINT COINCIDE
             DO 31 I = 1 , LONG1
   31          XM(IACONO + I -1) = COOR4(I)
           ELSE
C  NOEUDS ET POINT NE COINCIDE  PAS
             NTYELM = MAI2(3)
             NTRIA = 0
             NTQUA = 0
             CALL NBNINT(NTYELM,NDIM,MAIC,MAID,MAIG,MAIJ,MAIK,NN1,
     +                  NTRIA,NTQUA,NOPO,NSAMSO)
             IA = 1
             NOPFI  = MAI2(12)
             IF(NOPFI.NE.0) THEN
               WRITE(IMPRIM,400) NOPFI
               STOP
             ENDIF
C AS1          TOUS LES TABLEAUX SONT EN MEMOIRE CENTRALE (NOPFI=0)
             DO  30  I=1,NE
               CALL CLMAI5(MAI2,MAIC,MAIL,COOR4,IA,NTYE,NDSDE,NNO,NONO,
     +                    NPO,NOPO,COOR,NONO,NCGE,1)
C             NOMBRE DE NOEUDS DE L'ELEMENT
               CALL CORNO1(NDIM,NN1,NTRIA,NTQUA,NONO,NCGE,NNO,
     +        NONO,NPO,NOPO,COOR4,XM(IACONO),NSAMSO)
   30        CONTINUE
            ENDIF
            CALL CHARVI(B4,DB4,NDSM,NDSMT,ND,NOEB,NDIM,XM(IACNB),
     +                 VALMAX,VALMIN,NTYP)
         ELSE IF ( IEB .EQ. 4 ) THEN
C           ---  MAIL COOR ET COUPES :
C        POSSIBILITE DE CHARGER PLUSIEURS DEGRE DE LIBERTES
C         CALCUL DU NOMBRE DE D.L DIFFERENTS UTILISATION DU TABLEAU
C          NONO COMME TABLEAU INTERMEDIAIRES
           NONO(1) = NDLCOU(1)
           NBDL    = 1
           DO 42 I =  2 , NBCOUP
              K1 = NBDL
              DO 43 K = 1 , K1
                IF (NDLCOU(I) .EQ. NONO(K)) GOTO 43
                NBDL = NBDL + 1
                NONO(NBDL) = NDLCOU(I)
   43         CONTINUE
   42     CONTINUE
C         ADRESSAGE DU TABLEAU DES SOLUTIONS
          LONG = NBDL * NOE
          CALL READRE(2,'COUS',IACOUS,LONG,M,NRET)
          DO 44 K1 = 1 , NBDL
            IADRES  = IACOUS + NOE *(K1 -1)
            CALL TRMNDT(M,MAI2,MAI3,MAI5,MAI6,MAI7,MAI8,MAIC,MAID,MAIE,
     +        MAIG,MAIJ,MAIK,MAIL,COOR4,B4,DB4,XM(IADRES),NTYP,NONO(K1),
     +          NDSM,NDSMT,VMIN,VMAX)
   44     CONTINUE
C
C            CHARGEMENT DE LA SOLUTION
         CALL CHACOU(M,XM,MAI2,MAI3,MAIB,MAIC,MAIL,XM(IACOUS),COOR4,
     +               IACNB,COUMIN,COUMAX,NTYCOU,NDLCOU,NBCOUP,NEQUI)
         CALL TUER('COUS',M)
        ELSE IF ( IEB .EQ. 5 ) THEN
C           ---  FLUX
             LONG = NOEB
             CALL READRE(2,'COIS',IACNB,LONG,M,NRET)
C         LES D.L SONT NON CONSTANTS
             IF (NDIM .EQ. 2) THEN
              CALL TRMNDT(M,MAI2,MAI3,MAI5,MAI6,MAI7,MAI8,MAIC,MAID,
     +        MAIE,MAIG,MAIJ,MAIK,MAIL,COOR4,B4,DB4,XM(IACNB),NTYP,NDT,
     +          NDSM,NDSMT,VMIN,VMAX)
             ELSE
              PRINT*,' CAS NON TRAITE ACTUELLEMENT'
              CALL ARRET(20)
             ENDIF
            VALMIN = VMIN
            VALMAX = VMAX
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
      ENDIF
      END
