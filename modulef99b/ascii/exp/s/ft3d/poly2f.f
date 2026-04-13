      SUBROUTINE POLY2F(X,Y,NB,CFAC,CCONT,IFLAG)
      INTEGER NB,CFAC,CCONT,IFLAG
      REAL X(NB),Y(NB)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : AFFICHE UNE FACE CONVEXE FORME DE NB SOMMET NB <50
C  ---  CLIPPER PAR LE MASQUE COURANT (CLIPPING DE FACETTE CONVEXES)
C       CFAC= NUMERO DE COULEUR DE LA FACETTE
C       CCONT=NUMERO DE COULEUR DU CONTOUR
C       IFLAG: 0=TRACE DE LA FACETTE SEULE
C              1=TRACE DU CONTOUR SEUL
C              2=TRACE DE LA FACETTE ET DU CONTOUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     REMPLI LA POLY_LINE (ON SUPPOSE QUE X(1),Y(1) = X(N),Y(N) )
      include 'data_f3d.ins'
      REAL MINIX,MAXIX,MINIY,MAXIY,MSQ(4),COEF(3,4),PUIPP2,PUIPP1,LAMBDA
      REAL DD,XX(100),YY(100),XXX(100),YYY(100),EPS,EPSX,EPSY
      INTEGER I,PP1,PP2,NOUTP,N,M,L
      LOGICAL FLAG,SAVF
      PARAMETER(EPS=1.E-3)
 
      IF(NB.LE.1)RETURN
      MINIX=X(1)
      MAXIX=X(1)
      MINIY=Y(1)
      MAXIY=Y(1)
      DO 222 I=2,NB
        MINIX=MIN(MINIX,X(I))
        MAXIX=MAX(MAXIX,X(I))
        MINIY=MIN(MINIY,Y(I))
        MAXIY=MAX(MAXIY,Y(I))
222   CONTINUE
      CALL INQMSQ(MSQ(1),MSQ(2),MSQ(3),MSQ(4))
      EPSX=EPS*(MSQ(2)-MSQ(1))
      EPSY=EPS*(MSQ(4)-MSQ(3))
C     PRINT *,' POLY2D:MSQ=',MSQ
      IF(    MINIX.GE.MSQ(2)+EPSX
     &   .OR.MAXIX.LE.MSQ(1)-EPSX
     &   .OR.MINIY.GE.MSQ(4)+EPSY
     &   .OR.MAXIY.LE.MSQ(3)-EPSY
     & )THEN
C       REJET COMPLET
        RETURN
      ELSEIF( MINIX.GE.MSQ(1)-EPSX
     &   .AND.MAXIX.LE.MSQ(2)+EPSX
     &   .AND.MINIY.GE.MSQ(3)-EPSY
     &   .AND.MAXIY.LE.MSQ(4)+EPSY
     & )THEN
C       ACCEPTATION TOTALE
        IF(IFLAG.EQ.0.OR.IFLAG.EQ.2)THEN
          IF(CFAC.GE.0)CALL LIGH3(-1,-1,CFAC)
          CALL DEBFAC(0)
          CALL MOV2TO(X(1),Y(1))
          DO 1 I=2,NB
            CALL LIN2TO(X(I),Y(I))
1         CONTINUE
          CALL LIN2TO(X(1),Y(1))
          CALL FINFAC
        ENDIF
        IF(IFLAG.EQ.1.OR.IFLAG.EQ.2)THEN
          IF(CCONT.GE.0)CALL LIGH3(-1,-1,CCONT)
          CALL MOV2TO(X(1),Y(1))
          DO 2 I=2,NB
            CALL LIN2TO(X(I),Y(I))
2         CONTINUE
          CALL LIN2TO(X(1),Y(1))
        ENDIF
      ELSE
C       FACETTE DECOUPEE
        COEF(1,1)=1.
        COEF(2,1)=0.
        COEF(3,1)=-MSQ(1)
        COEF(1,2)=-1.
        COEF(2,2)=0.
        COEF(3,2)=MSQ(2)
        COEF(1,3)=0.
        COEF(2,3)=1.
        COEF(3,3)=-MSQ(3)
        COEF(1,4)=0.
        COEF(2,4)=-1.
        COEF(3,4)=MSQ(4)
        N=NB
        DO 4 I=1,N
          XX(I)=X(I)
          YY(I)=Y(I)
4       CONTINUE
C       POUR CHAQUE COTES DU MASQUE
        DO 100 L=1,4
          FLAG=.FALSE.
          NOUTP=0
          PP1=N
C         PUISSANCE DE PP1
          PUIPP1=COEF(1,L)*XX(PP1) + COEF(2,L)*YY(PP1) + COEF(3,L)
          DO 10 I=1,N
            PP2=I
C           PUISSANCE DE PP2
            PUIPP2=COEF(1,L)*XX(PP2) + COEF(2,L)*YY(PP2) + COEF(3,L)
C           INTERSECTION PP1 PP2 PAR LA DROITE
            IF(PUIPP1*PUIPP2.LT.0.)THEN
C             INTERSECTION
              DD=PUIPP1-PUIPP2
              LAMBDA=PUIPP1/DD
              NOUTP=NOUTP+1
              XXX(NOUTP)=XX(PP1)+LAMBDA*(XX(PP2)-XX(PP1))
              YYY(NOUTP)=YY(PP1)+LAMBDA*(YY(PP2)-YY(PP1))
              FLAG=.TRUE.
            ENDIF
            IF(PUIPP2.GE.0.)THEN
              NOUTP=NOUTP+1
              XXX(NOUTP)=XX(PP2)
              YYY(NOUTP)=YY(PP2)
            ELSE
              FLAG=.TRUE.
            ENDIF
            PP1=PP2
            PUIPP1=PUIPP2
10        CONTINUE
          IF(FLAG)THEN
            IF(NOUTP.EQ.0)RETURN
            N=NOUTP
            DO 101 M=1,N
              XX(M)=XXX(M)
              YY(M)=YYY(M)
101         CONTINUE
          ENDIF
100     CONTINUE
        SAVF=FCLIP
        FCLIP=.FALSE.
        IF(IFLAG.EQ.0.OR.IFLAG.EQ.2)THEN
          IF(N.GT.2)THEN
            IF(CFAC.GE.0)CALL LIGH3(-1,-1,CFAC)
            CALL DEBFAC(0)
            CALL MOV2TO(XX(N),YY(N))
            DO 6 I=1,N
              CALL LIN2TO(XX(I),YY(I))
6           CONTINUE
            CALL FINFAC
          ENDIF
        ENDIF
        IF(IFLAG.EQ.1.OR.IFLAG.EQ.2)THEN
          IF(CCONT.GE.0)CALL LIGH3(-1,-1,CCONT)
          CALL MOV2TO(XX(N),YY(N))
          DO 7 I=1,N
            CALL LIN2TO(XX(I),YY(I))
7         CONTINUE
        ENDIF
        FCLIP=SAVF
      ENDIF   
      END
