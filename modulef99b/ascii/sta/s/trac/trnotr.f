      SUBROUTINE TRNOTR(M,NOP2,NOP5,IA,COOR4,ARET,LONGAR,
     +                  IENUM,ITYNUM,ITRAC,ITRAIT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : LIRE ET TRACER NOP5 ET COOR4 ( ALIAS NOP4 )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IENUM : 0 RIEN , 1 ELEMENT , 2 POINT , 3 NOEUD , 4 SOUS DOMAINE
C          5 REF  , 6 REF POINT , 7 REF NOEUD , 8 REF ARETE
C  ITYNUM : 0 TOUT OU NUMERO A CONSIDERER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE INRIA 1986
C  ...................................................................
      DIMENSION NOP5(*),COOR4(*),NONO(100),NOPOI(100),COORP(200),
     +         NREF(100),NTOT(9),XX(100),YY(100),M(*)
      INTEGER ARET(4,LONGAR),NOP2(*),C1,C2
      INTEGER COULRF
      EXTERNAL COULRF
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
C
      CALL INBCOL(NBRCOL)
C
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
C     ------------------------------------------------------------------
C     -----------           TRACE DES ARETES                 -----------
C     ------------------------------------------------------------------
C     POUR LES NUMEROS DE SOUS DOMAINES ON TRACE D'ABORD LES NUMEROS
      IF (IENUM .EQ. 4) GOTO 36
   37 CONTINUE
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
         IF(IOPT.EQ.0.OR.IOPT.EQ.1)THEN
C           CONTOUR
            CALL THICK(0.5)
         ELSE
            CALL THICK(0.01)
         END IF
C        COULEUR PARTICULIERE
         CALL LIGH3(-1,-1,COULRF(NUMERO+5))
         IF ( IEZOOM .EQ. 2 ) THEN
C           COULEUR DU FOND (EFFACEMENT)
            CALL LIGH3(-1,-1,0)
         END IF
         IF ( IEZOOM .EQ. 4 ) THEN
C           COULEUR PARTICULIERE
            CALL LIGH3(-1,-1,COULRF(-1))
         END IF
         IF ( IEZOOM .EQ. 2  .OR.  IEZOOM .EQ. 4 ) CALL THICK(0.01)
         CALL DRAW3(ITRAIT)
         CALL POLY2(XX,YY,2)
         CALL LIGH3(-1,-1,COULRF(-1))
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
   35 CONTINUE
C     SI ON IMPRIME LES NUMEROS DE SOUS DOMAINES ON SORT ICI
      IF (IENUM .EQ. 4) RETURN
   36 CONTINUE
C
      IF ( IENUM .NE. 0 ) THEN
C     ------------------------------------------------------------------
C     -----------        BOUCLE SUR LES ELEMENTS            -----------
C     ------------------------------------------------------------------
         DO 50 IEL=1,NE
            IELSEC = 1
            IF ( IEZOOM .EQ. 2  .OR.  IEZOOM .EQ. 4 ) THEN
C              EFFACEMENT OU SELECTION DES ELEMENTS :
               DO 5 KK=1,LONGAR
                  ITEST = ARET(4,KK)
                  IF ( IEL .NE. ITEST ) THEN
                     GO TO 5
                  ELSE
                   GO TO 6
                  END IF
    5          CONTINUE
               IELSEC = 0
            END IF
    6       CONTINUE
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
   11       CONTINUE
            IF (NCOPNP .EQ. 1) GOTO 13
            IA = IA+1
            NPO    = NOP5(IA)
            DO 12 I=1,NPO
               IA = IA+1
               NOPOI(I) = NOP5(IA)
   12       CONTINUE
            GOTO 15
   13       NPO    = NNO
            DO 14 I=1,NPO
               NOPOI(I) = NONO(I)
   14       CONTINUE
   15       IB = 0
            DO 16 I=1,NPO
               NPOI = ( NOPOI(I)-1 ) * NDIM
               DO 16 J=1,NDIM
                  IB = IB+1
                  COORP(IB) = COOR4(NPOI+J)
   16       CONTINUE
            NBRE = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE)
            DO 17 I=1,NBRE
               NREF(I) = 0
   17       CONTINUE
            IA = IA+1
            IF (NMAE .EQ .0) GO TO 24
            INING = NOP5(IA)
            KS = NBSOME(NCGE)
            KA = KS+NBAREG(NCGE)
            KF = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE)
            GOTO (18,20,22),INING
   18       K1 = KA+1
            DO 19 I=K1,KF
               IA = IA+1
               NREF(I) = NOP5(IA)
   19       CONTINUE
   20       K1 = KS+1
            DO 21 I=K1,KA
               IA = IA+1
               NREF(I) = NOP5(IA)
   21       CONTINUE
   22       CONTINUE
            DO 23 I=1,KS
               IA = IA+1
               NREF(I) = NOP5(IA)
   23       CONTINUE
            IA = IA+1
   24       CONTINUE
            IF ( IELSEC .EQ. 0 ) GO TO 50
C              ------   LE CENTRE DE GRAVITE :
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
   25       CONTINUE
            XG = XG / FLOAT(NPO)
            YG = YG / FLOAT(NPO)
            DX = XMAX - XMIN
            DY = YMAX - YMIN
C           ------   LES NUMEROS :
            IF ( IENUM .EQ. 1 ) THEN
C              NUMERO DES ELEMENTS :
               CALL TRNOIE(IENUM,ITYNUM,IEL,XG,YG,DX,DY,NPO,NOPOI,
     +                  M(IAPO),NOP2,NREF,COOR4,NNO,NONO,M(IANO),NCGE)
            ELSE IF ( IENUM .EQ. 4 ) THEN
C              NUMERO DES SOUS-DOMAINE :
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
   27             CONTINUE
                  NBRE = NBRE + 1
                  IF ( NCGE .NE. 2  .AND.  NCGE .NE. 9 ) THEN
                     XX(NBRE) = XX(1)
                     YY(NBRE) = YY(1)
                  ELSE
                     XX(NBRE) = COOR4(2*NOPOI(NBRE)-1)
                     YY(NBRE) = COOR4(2*NOPOI(NBRE)  )
                  END IF
C                 REMPLISSAGE
                  C2=C1
                  CALL POLY2F(XX,YY,NBRE,C1,C2,0)
               END IF
               CALL TRNOIE(IENUM,ITYNUM,NDSDE,XG,YG,DX,DY,NPO,NOPOI,
     +                  M(IAPO),NOP2,NREF,COOR4,NNO,NONO,M(IANO),NCGE)
            ELSE
C              AUTRES NUMEROS :
               NUMERO = 0
               DXX=DX/1.4
               DYY=DY/1.4
               CALL TRNOIE(IENUM,ITYNUM,NUMERO,XG,YG,DXX,DYY,NPO,NOPOI,
     +                  M(IAPO),NOP2,NREF,COOR4,NNO,NONO,M(IANO),NCGE)
            END IF
   50    CONTINUE
      END IF
C
      IF (IENUM .EQ. 4) GOTO 37
      IF ( IENUM .EQ. 2  .OR.  IENUM .EQ. 6  .OR. IENUM .EQ. 5 )
     +    CALL TUER('XXPO',M)
      IF ( IENUM .EQ. 3  .OR.  IENUM .EQ. 7  .OR. IENUM .EQ. 5 )
     +    CALL TUER('XXNO',M)
      END
