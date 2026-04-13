      SUBROUTINE TRMCTR(M,MAI2,MAI3,MAIC,MAIK,MAIL,COOR4,
     +                  ARET,LONGAR,IENUM,ITYNUM,ITRAC,ITRAIT,ADRENO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : LIRE ET TRACER MAIL ET COOR4
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IENUM : 0 RIEN , 1 ELEMENT , 2 POINT , 3 NOEUD , 4 SOUS DOMAINE
C          5 REF  , 6 REF POINT , 7 REF NOEUD , 8 REF ARETE , 9 REF FACE
C  ITYNUM : 0 TOUT OU NUMERO A CONSIDERER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE B. MULLER INRIA 1987
C  ...................................................................
      PARAMETER (LREF = 100)
      DIMENSION COOR4(*),NONO(100),NOPOI(100),COORP(200),
     +          NREF(LREF),XX(100),YY(100),M(*),MAI2(*),MAI3(*),
     +          MAIC(*),MAIL(*)
      REAL MAIK(*)
      INTEGER ARET(4,LONGAR),C2,C1,ADRENO(*)
      INTEGER COULRF
      EXTERNAL COULRF
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
C
      CALL INBCOL(NBRCOL)
C
      IA     = 1
      NDIM   = MAI2(1)
      NCOPNP = MAI2(8)
      NE     = MAI3(1)
      NOE    = MAI3(2)
      NP     = MAI3(3)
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
      IF ( IENUM .NE. 0 ) THEN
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
         DO 7 I=1,LREF
         NREF(I)=0
    7    CONTINUE
         IFLAG = 0
         CALL CLMAI5(MAI2,MAIC,MAIL,COOR4,IA,NTYE,NDSDE,NNO,NONO,NPO,
     +       NOPOI,COORP,NREF,NCGE,IFLAG)
         IF (NCOPNP .EQ. 1) THEN
            NPO    = NNO
            DO 14 I=1,NPO
              NOPOI(I) = NONO(I)
   14       CONTINUE
         ENDIF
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
         DX = XMAX - XMIN
         DY = YMAX - YMIN
C        ------   LES NUMEROS :
         IF ( IENUM .EQ. 1 ) THEN
C           NUMERO DES ELEMENTS :
            CALL TRMCIE(IENUM,ITYNUM,IEL,XG,YG,DX,DY,NPO,NOPOI,M(IAPO),
     +                  MAI2,MAIK,NREF,COOR4,NNO,NONO,M(IANO),NCGE,NTYE,
     +                  ADRENO)
         ELSE IF ( IENUM .EQ. 4 ) THEN
C           NUMERO DES SOUS-DOMAINE :
            IF ( NBRCOL .GT. 2 ) THEN
               IF ( IEZOOM .EQ. 2 ) THEN
                  C1=0
               ELSE
                  C1=COULRF(NDSDE+1)
               END IF
               NBRE = NBAREG(NCGE)
               DO 27 J=1,NBRE
                  JJ = NOPOI(J)
                  XX(J) = COOR4(2*JJ-1)
                  YY(J) = COOR4(2*JJ  )
   27          CONTINUE
               NBRE = NBRE + 1
               IF ( NCGE .NE. 2  .AND.  NCGE .NE. 9 ) THEN
                  XX(NBRE) = XX(1)
                  YY(NBRE) = YY(1)
               ELSE
                  XX(NBRE) = COOR4(2*NOPOI(NBRE)-1)
                  YY(NBRE) = COOR4(2*NOPOI(NBRE)  )
               END IF
C              REMPLISSAGE
               C2=C1
               CALL POLY2F(XX,YY,NBRE,C1,C2,0)
            END IF
            CALL TRMCIE(IENUM,ITYNUM,NDSDE,XG,YG,DX,DY,NPO,NOPOI,M(IAPO)
     +                ,MAI2,MAIK,NREF,COOR4,NNO,NONO,M(IANO),NCGE,NTYE,
     +                  ADRENO)
         ELSE
C           AUTRES NUMEROS :
            NUMERO = 0
            DXX=DX/1.4
            DYY=DY/1.4
            CALL TRMCIE(IENUM,ITYNUM,NUMERO,XG,YG,DXX,DYY,NPO,NOPOI,
     +        M(IAPO),MAI2,MAIK,NREF,COOR4,NNO,NONO,M(IANO),NCGE,NTYE,
     +                  ADRENO)
         END IF
   50 CONTINUE
      END IF
C
      DO 35 I=1,LONGAR
         IOPT   = ARET(4,I)
         NUMERO = ARET(3,I)
         IF ( ITRAC .EQ. 1 ) THEN
C           ---   TOUTE LA TRIANGULATION   ---
         ELSE IF ( ITRAC .EQ. 2 ) THEN
C           ---   CONTOUR SEUL   ---
            IF ( IOPT .NE. 0  .AND.  IOPT .NE. 1 ) GO TO 35
         ELSE IF ( ITRAC .EQ. 3 ) THEN
C           ---   LES ARETES REFERENCEES   ---
             IF ( IOPT .NE. 1  .AND.  IOPT .NE. 3 ) GO TO 35
         END IF
         NUM1 = ARET(1,I)
         NUM2 = ARET(2,I)
         IX1  = NDIM * ( NUM1 - 1 ) + 1
         IY1  = NDIM * ( NUM1 - 1 ) + 2
         XX(1) = COOR4(IX1)
         YY(1) = COOR4(IY1)
         IX2  = NDIM * ( NUM2 - 1 ) + 1
         IY2  = NDIM * ( NUM2 - 1 ) + 2
         XX(2) = COOR4(IX2)
         YY(2) = COOR4(IY2)
         IF ( IENUM .EQ. 8  .OR.  IENUM .EQ. 5 ) THEN
            IF ( NUMERO .EQ. 0 ) GO TO 34
            IF ( ITYNUM .NE. 0 ) THEN
               IF ( NUMERO .NE. ITYNUM ) GO TO 34
            END IF
            XXX  = ( XX(1) + XX(2) ) / 2.
            YYY  = ( YY(1) + YY(2) ) / 2.
            DX  = ABS( XX(1) - XX(2) )
            DY  = ABS( YY(1) - YY(2) )
            CALL THICK(0.01)
            CALL TRNONU(NUMERO,8,XXX,YYY,DX,DY)
         END IF
   34    CONTINUE
         IF(IOPT.EQ.0.OR.IOPT.EQ.1)THEN
C           CONTOUR
            CALL THICK(0.5)
         ELSE
            CALL THICK(0.01)
         END IF
C        COULEUR PARTICULIERE
         CALL LIGH3(-1,-1,COULRF(NUMERO+5))
         IF ( IEZOOM .EQ. 2 ) THEN
C          COULEUR DU FOND (EFFACEMENT)
           CALL LIGH3(-1,-1,0)
         END IF
         IF ( IEZOOM .EQ. 4 ) THEN
C        COULEUR PARTICULIERE
            CALL LIGH3(-1,-1,COULRF(-1))
         END IF
         IF ( IEZOOM .EQ. 2  .OR.  IEZOOM .EQ. 4 ) CALL THICK(0.01)
         CALL DRAW3(ITRAIT)
         CALL POLY2(XX,YY,2)
         CALL LIGH3(-1,-1,COULRF(-1))
   35 CONTINUE
C
      IF ( IENUM .EQ. 2  .OR.  IENUM .EQ. 6  .OR. IENUM .EQ. 5 )
     +    CALL TUER('XXPO',M)
      IF ( IENUM .EQ. 3  .OR.  IENUM .EQ. 7  .OR. IENUM .EQ. 5 )
     +    CALL TUER('XXNO',M)
      END
