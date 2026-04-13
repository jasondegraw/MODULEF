      SUBROUTINE TRNOSH(M,NOP2,NOP5,IA,COOR4,ARET,LONGAR,SHRINK,
     +           IENUM,ITYNUM,ITRAIT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : LIRE ET TRACER NOP5 ET COOR4 ( ALIAS NOP4 )  AVEC SHRINK
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  TRACE DES NUMEROS :
C  IENUM : 0 RIEN , 1 ELEMENT , 2 POINT , 3 NOEUD , 4 SOUS DOMAINE
C          5 REF  , 6 REF POINT , 7 REF NOEUD , 8 REF ARETE , 9 REF FACE
C  ITYNUM : 0 TOUT OU NUMERO A CONSIDERER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE INRIA 1986
C  ...................................................................
      DIMENSION NOP5(*),COOR4(*),NONO(100),NOPOI(100),COORP(200),
     +         NREF(100), NTOT(9),XX(100),YY(100),M(*),NOP2(*)
      INTEGER ARET(4,LONGAR),COULRF,C1,C2
      EXTERNAL COULRF
      COMMON/ COMTRZ / IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
C
      CALL INBCOL(NBRCOL)
      NDIM   = NOP2(1)
      NCOPNP = NOP2(4)
      NE     = NOP2(5)
      NOE    = NOP2(15)
      NP     = NOP2(22)
      IAPO   = 1
      IANO   = 1
      IF ( IENUM .EQ. 2  .OR.  IENUM .EQ. 5  .OR.  IENUM .EQ. 6 ) THEN
         CALL READRE(1,'XXPO',IAPO,NP,M,NRET)
          DO 1 I=1,NP
             M( IAPO + I - 1 ) = 1000000
    1     CONTINUE
      END IF
      IF ( IENUM .EQ. 3  .OR.  IENUM .EQ. 7  .OR.  IENUM .EQ. 5 ) THEN
         CALL READRE(1,'XXNO',IANO,NOE,M,NRET)
          DO 2 I=1,NOE
             M( IANO + I - 1 ) = 1000000
    2     CONTINUE
      END IF
C
C     BOUCLE SUR LES ELEMENTS
C
      DO 50 IEL=1,NE
         IELSEC = 1
         IF ( IEZOOM .EQ. 2  .OR.  IEZOOM .EQ. 4 ) THEN
C           EFFACEMENT OU SELECTION DES ELEMENTS :
            DO 5 KK=1,LONGAR
               ITEST = ARET(4,KK)
               IF ( IEL .NE. ITEST ) THEN
                  GO TO 5
               ELSE
                GO TO 6
               END IF
    5       CONTINUE
            IELSEC = 0
         END IF
    6    CONTINUE
C           CAS STANDARD OU ELEMENT SELECTIONNE EN CAS D EFFACEMENT :
         NCGE   = NOP5(IA)
         IA = IA+1
         NMAE   = NOP5(IA)
         IA = IA+1
         NDSDE  = NOP5(IA)
         IA = IA+1
         NNO    = NOP5(IA)
         DO 11 I=1,NNO
            IA = IA+1
            NONO(I) = NOP5(IA)
   11    CONTINUE
         IF (NCOPNP .EQ. 1) GOTO 13
         IA = IA+1
         NPO    = NOP5(IA)
         DO 12 I=1,NPO
           IA = IA+1
            NOPOI(I) = NOP5(IA)
   12    CONTINUE
         GOTO 15
   13    NPO    = NNO
         DO 14 I=1,NPO
            NOPOI(I) = NONO(I)
   14    CONTINUE
   15    IB = 0
         DO 16 I=1,NPO
            NPOI = ( NOPOI(I)-1 ) * NDIM
            DO 16 J=1,NDIM
               IB = IB+1
               COORP(IB) = COOR4(NPOI+J)
   16    CONTINUE
         NBRE = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE)
         DO 17 I=1,NBRE
            NREF(I) = 0
   17    CONTINUE
         IA = IA+1
         IF (NMAE .EQ .0) GO TO 24
         INING = NOP5(IA)
         KS = NBSOME(NCGE)
         KA = KS+NBAREG(NCGE)
         KF = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE)
         GOTO (18,20,22),INING
   18    K1 = KA+1
         DO 19 I=K1,KF
            IA = IA+1
            NREF(I) = NOP5(IA)
   19    CONTINUE
   20    K1 = KS+1
         DO 21 I=K1,KA
            IA = IA+1
            NREF(I) = NOP5(IA)
   21    CONTINUE
   22    CONTINUE
         DO 23 I=1,KS
            IA = IA+1
            NREF(I) = NOP5(IA)
   23    CONTINUE
         IA = IA+1
   24    CONTINUE
         IF ( IELSEC .EQ. 0 ) GO TO 50
C        ------   LE CENTRE DE GRAVITE :
         XG = COORP(1)
         XMIN = XG
         XMAX = XG
         YG = COORP(2)
         YMIN = YG
         YMAX = YG
         IP = 2
         DO 25 J=2,NPO
            IP = IP + 1
            XG = XG + COORP(IP)
            XMIN = MIN( XMIN,COORP(IP) )
            XMAX = MAX( XMAX,COORP(IP) )
            IP = IP + 1
            YG = YG + COORP(IP)
            YMIN = MIN( YMIN,COORP(IP) )
            YMAX = MAX( YMAX,COORP(IP) )
   25    CONTINUE
         XG = XG / FLOAT(NPO)
         YG = YG / FLOAT(NPO)
         IF ( NCGE .EQ. 9 ) THEN
            IP = 2
            XG = COORP(2*IP-1)
            YG = COORP(2*IP  )
         END IF
         DX = XMAX - XMIN
         DY = YMAX - YMIN
C        ------   SHRINK DE COORP :
         IF ( NCGE .NE. 9 ) THEN
            DO 26 J=1,NPO
               COORP(2*J-1) = XG + SHRINK * ( COORP(2*J-1) - XG )
               COORP(2*J  ) = YG + SHRINK * ( COORP(2*J  ) - YG )
   26       CONTINUE
         ELSE
            DO 261 J=1,NPO,2
               COORP(2*J-1) = XG + SHRINK * ( COORP(2*J-1) - XG )
               COORP(2*J  ) = YG + SHRINK * ( COORP(2*J  ) - YG )
  261       CONTINUE
         END IF
C        ------   LA COURBE A TRACER :
         NBRE = NBAREG(NCGE)
         DO 27 J=1,NBRE
            XX(J) = COORP(2*J-1)
            YY(J) = COORP(2*J  )
   27    CONTINUE
         NBRE = NBRE + 1
         IF ( NCGE .NE. 2  .AND.  NCGE .NE. 9 ) THEN
            XX(NBRE) = XX(1)
            YY(NBRE) = YY(1)
         ELSE
            XX(NBRE) = COORP(2*NBRE-1)
            YY(NBRE) = COORP(2*NBRE  )
         END IF
C
         CALL THICK(0.01)
         CALL DRAW3(ITRAIT)
         IF ( NBRCOL .GT. 1 ) THEN
            IF ( IEZOOM .EQ. 2 ) THEN
C               EFFACEMENT
C             COULEUR DES FACES= FOND
              C1=0
C             COULEUR CONTOUR = FOND
              C2=0
            ELSE
C             COULEUR DES FACES
              C1=COULRF(NDSDE+1)
C             COULEUR CONTOUR = PARTICULIERE
              C2=COULRF(-1)
            END IF
            IF ( IENUM .EQ. 4 ) THEN
C              REMPLISSAGE  + CONTOUR
               CALL POLY2F(XX,YY,NBRE,C1,C2,2)
            ELSE
C              TRACE DU CONTOUR SEUL
               CALL POLY2F(XX,YY,NBRE,C1,C2,1)
            ENDIF
         ELSE
            IF ( IEZOOM .EQ. 2 ) THEN
C               EFFACEMENT
C             COULEUR DES FACES= FOND
              C1=0
C             COULEUR CONTOUR = FOND
              C2=0
            ELSE
C             COULEUR DES FACES = FOND
              C1=0
C             COULEUR CONTOUR = PAS FOND
              C2=1
            ENDIF
            IF ( IENUM .EQ. 4 ) THEN
C             REMPLISSAGE + CONTOUR
              CALL POLY2F(XX,YY,NBRE,C1,C2,2)
            ELSE
C             TRACE DU CONTOUR SEUL
              CALL POLY2F(XX,YY,NBRE,C1,C2,1)
            ENDIF
         END IF
C        ------   LES NUMEROS :
         DX = DX * SHRINK
         DY = DY * SHRINK
         IF ( IENUM .EQ. 1 ) THEN
C           NUMERO DES ELEMENTS :
            CALL TRNOIE(IENUM,ITYNUM,IEL,XG,YG,DX,DY,NPO,NOPOI,
     +                  M(IAPO),NOP2,NREF,COOR4,NNO,NONO,M(IANO),NCGE)
         ELSEIF ( IENUM .EQ. 4 ) THEN
C           NUMERO DES SOUS-DOMAINE :
            CALL TRNOIE(IENUM,ITYNUM,NDSDE,XG,YG,DX,DY,NPO,NOPOI,
     +                  M(IAPO),NOP2,NREF,COOR4,NNO,NONO,M(IANO),NCGE)
         ELSE
C           AUTRES NUMEROS :
            NUMERO = 0
            DXX=DX/1.4
            DYY=DY/1.4
            CALL TRNOIE(IENUM,ITYNUM,NUMERO,XG,YG,DXX,DYY,NPO,NOPOI,
     +                  M(IAPO),NOP2,NREF,COOR4,NNO,NONO,M(IANO),NCGE)
         END IF
   50 CONTINUE
      IF ( IENUM .EQ. 8  .OR.  IENUM .EQ. 5 ) THEN
C        ---   REFERENCE ARETE :
         DO 34 I=1,LONGAR
            NUM1 = ARET(1,I)
            NUM2 = ARET(2,I)
            IX1  = NDIM * ( NUM1 - 1 ) + 1
            IY1  = NDIM * ( NUM1 - 1 ) + 2
            IX2  = NDIM * ( NUM2- 1 ) + 1
            IY2  = NDIM * ( NUM2 - 1 ) + 2
            NUMERO = ARET(3,I)
            IF ( ITYNUM .NE. 0 ) THEN
               IF ( NUMERO .NE. ITYNUM ) GO TO 34
            END IF
            XXX  = ( COOR4(IX1) + COOR4(IX2) ) / 2.
            YYY  = ( COOR4(IY1) + COOR4(IY2) ) / 2.
            DX  = ABS( COOR4(IX1) - COOR4(IX2) )
            DY  = ABS( COOR4(IY1) - COOR4(IY2) )
            DX=DX*SHRINK
            DY=DY*SHRINK
            CALL TRNONU(NUMERO,8,XXX,YYY,DX,DY)
   34    CONTINUE
      ENDIF
      IF ( IENUM .EQ. 2  .OR.  IENUM .EQ. 6  .OR. IENUM .EQ. 5 )
     +    CALL TUER('XXPO',M)
      IF ( IENUM .EQ. 3  .OR.  IENUM .EQ. 7  .OR. IENUM .EQ. 5 )
     +    CALL TUER('XXNO',M)
      END
