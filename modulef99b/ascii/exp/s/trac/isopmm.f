      SUBROUTINE ISOPMM(M,XM,NUMNOP,NOP2,COOR4,NOP5,IEB,NFB,B2,B4,DB4,
     +                  IACNB,NCAS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES EXTREMAS REELS DE L'OBJET
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B MULLER PL. GEORGE INRIA 1987
C  ...................................................................
      DIMENSION M(*),XM(*),COOR4(*),NOP5(*)
      INTEGER B2(*),NOP2(*),B4(*)
      DOUBLE PRECISION DB4(*)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
  100 FORMAT(' %% ERREUR ISOPMM : NOE (NOPO) : ',I6,' NOE (B) : ',I6)
  200 FORMAT(' %% ERREUR ISOPMM : NTYP (B) : ',I6)
  300 FORMAT(' %% ERREUR ISOPMM : ND = 0 ')
C      TOTO = XM(1)       OPTIMISEUR
      NUMBER = NUMNOP
      IMPRIM = IINFO('IMPRIMANTE')
      NDIM   = NOP2(1)
C      NCOPNP = NOP2(4)   OPTIMISEUR
C      NE     = NOP2(5)   OPTIMISEUR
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
      IF ( IEB .NE. 0 ) THEN
         NTYP = B2(1)
C         NOEB = B2(7)    OPTIMISEUR
         NDSM = B2(3)
         ND = B2(9)
C         NP1 = NOE + 1   OPTIMISEUR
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
         LONG = NOE * ND * NDSM
         IF (IEB .EQ. 2 .OR. IEB .EQ. 4) LONG = 2*LONG
         CALL READRE(2,'COIS',IACNB,LONG,M,NRET)
         IF ( IEB .EQ. 1 ) THEN
C           ---  NOPO ET ISOVALEURS : CAS CLASSIQUE CALCUL DES EXTREMA
C       LE NOMBRE DE NOEUDS A PRENDRE EN CONSIDERATION EST CELUI DE NOPO
C
          CALL CHARB4(LONG,B4,DB4,NTYP,NDSM,NDSMT,ND,NDT,
     +                  M(IACNB),VMIN,VMAX)
           VALMIN = VMIN
           VALMAX = VMAX
C
C      CHARGEMENT DE LA HAUTEUR PIEZOMETRIC SI IEB = 2
C
         ELSE IF ( IEB .EQ. 2) THEN
C
C      CHARGEMENT DE LA HAUTEUR PIEZOMETRIC SI IEB = 2
C
           LONG1 = LONG / 2
           CALL CHARB4(LONG1,B4,DB4,NTYP,NDSM,NDSMT,ND,NDT,
     +                  M(IACNB),V1,V2)
           IADRES = LONG1 + 1
           IACNB1 = IACNB + LONG1
           CALL CHARB4(LONG1,B4(IADRES),DB4(IADRES),NTYP,NDSM,NDSMT,ND,
     +                  NDT,M(IACNB1),V1,V2)
         ELSE IF ( IEB .EQ. 3 ) THEN
C
C        PRESSION MAXIMALE
C
           IADRES = 2*NOE + 1
           CALL CHARB4(LONG,B4(IADRES),DB4(IADRES),NTYP,NDSM,NDSMT,ND,
     +                  NDT,M(IACNB),VMIN,VMAX)
           VALMIN = VMIN
           VALMAX = VMAX
         ELSE IF ( IEB .EQ. 4) THEN
C
C       HAUTEUR PIEZOMETRIQUE MAXIMALE
C
           LONG1 = LONG / 2
           IADRES = 2*NOE + 1
           CALL CHARB4(LONG1,B4(IADRES),DB4(IADRES),NTYP,NDSM,NDSMT,ND,
     +                  NDT,M(IACNB),V1,V2)
           IADRES = IADRES+LONG1
           IACNB1 = IACNB + LONG1
           CALL CHARB4(LONG1,B4(IADRES),DB4(IADRES),NTYP,NDSM,NDSMT,ND,
     +                  NDT,M(IACNB1),V1,V2)
C
        ENDIF
      ENDIF
      IF (IEB .EQ. 2 .OR . IEB .EQ. 4) THEN
C
C        ON DOIT DETERMINER LE MIN ET MAX DES HAUTEURS PIEZOMETRIC
C     ------   CHARGEMENT DU COMMON :
          V1 = XM(IACNB ) + COOR4(2)
          VMIN = V1
          VMAX = V1
          DO 10 I = 2 , NOE
             V1 = XM(IACNB + I -1) + COOR4(2*I)
            IF (VMIN .GT. V1) VMIN = V1
            IF (VMAX .LT. V1) VMAX = V1
   10    CONTINUE
        VALMIN = VMIN
        VALMAX = VMAX
      ENDIF
      XMIO(NUMBER) = XMIN
      XMAO(NUMBER) = XMAX
      YMIO(NUMBER) = YMIN
      YMAO(NUMBER) = YMAX
      END
