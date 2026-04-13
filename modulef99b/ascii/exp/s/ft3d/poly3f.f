      SUBROUTINE POLY3F(X,Y,Z,NB,CFAC,CCONT,IFLAG)
      INTEGER NB,CFAC,CCONT,IFLAG
      REAL X(NB),Y(NB),Z(NB)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : AFFICHE UNE FACE CONVEXE FORME DE NB SOMMET NB <50
C  ---  CLIPPER PAR LE MASQUE COURANT (CLIPPING DE FACETTE CONVEXES)
C       CFAC= NUMERO DE COULEUR DE LA FACETTE
C       CCONT=NUMERO DE COULEUR DU CONTOUR
C       IFLAG: 0=TRACE DE LA FACETTE SEULE
C              1=TRACE DU CONTOUR SEUL
C              2=TRACE DE LA FACETTE ET DU CONTOUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     REMPLI LA POLY_LINE (ON SUPPOSE QUE X(1),Y(1),Z(1) = X(N),Y(N),Z(N
      COMMON/F3DPOL/MAT,MAT1
      REAL MAT(4,4),MAT1(4,4)
      include 'data_f3d.ins'
      REAL MSQ(4),COEF(4,6),PUIPP2,PUIPP1,LAMBDA,POIN(4)
      REAL DD,XX(100),YY(100),ZZ(100),XXX(100),YYY(100),ZZZ(100)
      INTEGER I,J,PP1,PP2,NOUTP,N,M,L,LMI,LMA
      LOGICAL FLAG,SAVF(3)
       
      IF(NB.LE.1)RETURN
      DO 12 I=1,4
        DO 11 J=1,6
          COEF(I,J)=0.
11      CONTINUE
12    CONTINUE
 
C     CALCUL DES COEF DES PLANS DE SECTIONS
      IF(.NOT.FPERS)THEN
C       PROJECTION ORTHOGONALE
        MSQ(1)=WITHN(1)
        MSQ(2)=WITHN(2)
        MSQ(3)=WITHN(3)
        MSQ(4)=WITHN(4)
        COEF(4,1)=-MSQ(1)
        COEF(4,2)=MSQ(2)
        COEF(4,3)=-MSQ(3)
        COEF(4,4)=MSQ(4)
        COEF(1,1)=1.
        COEF(1,2)=-1.
        COEF(2,3)=1.
        COEF(2,4)=-1.
      ELSE
C       PERSPECTIVE
c        MSQ(1)=-WITHN3(3)
c        MSQ(2)= WITHN3(3)
c        MSQ(3)=-WITHN3(4)
c        MSQ(4)= WITHN3(4)
        MSQ(1)=WITHN(1)
        MSQ(2)=WITHN(2)
        MSQ(3)=WITHN(3)
        MSQ(4)=WITHN(4)

C        PRINT*,'POLY3F:MSQ(1)=',MSQ(1),' MSQ(2)=',MSQ(2)
C     +              ,' MSQ(3)=',MSQ(3),' MSQ(4)=',MSQ(4)
        COEF(1,1)=-1.
        COEF(1,2)=1.
        COEF(2,3)=-1.
        COEF(2,4)=1.
        COEF(3,1)=-MSQ(2)
        COEF(3,2)=MSQ(1)
        COEF(3,3)=-MSQ(4)
        COEF(3,4)=MSQ(3)
      ENDIF
C     CLIPP EN Z
      COEF(3,5)=-1.
      COEF(3,6)=1.
      COEF(4,5)=-WITHN3(5)
      COEF(4,6)= WITHN3(6)
C      PRINT*,'     POLY3F:WITHN3(5)=',WITHN3(5),' WITHN3(6)=',WITHN3(6)
C
      N=NB
      DO 4 I=1,N
        POIN(1)=X(I)
        POIN(2)=Y(I)
        POIN(3)=Z(I)
        POIN(4)=1.
C       ON PASSE DANS LE REPERE OBSERVATEUR
        CALL TRSFO1(POIN,MAT)
        XX(I)=POIN(1)
        YY(I)=POIN(2)
        ZZ(I)=POIN(3)
C        PRINT*,'    POLY3F:X=',POIN(1),' Y=',POIN(2),' Z=',POIN(3)
4     CONTINUE
 
      LMI=1
      LMA=6
      IF(.NOT.FCLIP3)LMI=5
      IF(.NOT.FCLIPZ)LMA=4
 
      DO 100 L=LMI,LMA
C        PRINT*,'   POLY3F:L=',L,' COEF1=',COEF(1,L),' COEF2=',COEF(2,L)
C     +            ,' COEF3=',COEF(3,L),' COEF4=',COEF(4,L)
        IF(N.EQ.0)THEN
          RETURN
        ENDIF
        FLAG=.FALSE.
        NOUTP=0
        PP1=N
C       PUISSANCE DE PP1
        PUIPP1=COEF(1,L)*XX(PP1)+COEF(2,L)*YY(PP1)+COEF(3,L)*ZZ(PP1)
     &                +COEF(4,L)
        DO 10 I=1,N
          PP2=I
C         PUISSANCE DE PP2
          PUIPP2=COEF(1,L)*XX(PP2)+COEF(2,L)*YY(PP2)+COEF(3,L)*ZZ(PP2)
     &              +COEF(4,L)
C         INTERSECTION PP1 PP2 PAR LA DROITE
C          PRINT*,'       POLY3F:PUIPP1=',PUIPP1,' PUIPP2=',PUIPP2
          IF(PUIPP1*PUIPP2.LT.0.)THEN
            DD=PUIPP1-PUIPP2
            LAMBDA=PUIPP1/DD
            NOUTP=NOUTP+1
            XXX(NOUTP)=XX(PP1)+LAMBDA*(XX(PP2)-XX(PP1))
            YYY(NOUTP)=YY(PP1)+LAMBDA*(YY(PP2)-YY(PP1))
            ZZZ(NOUTP)=ZZ(PP1)+LAMBDA*(ZZ(PP2)-ZZ(PP1))
C            PRINT*,'                   NOUTP=',NOUTP
            FLAG=.TRUE.
          ENDIF
          IF(PUIPP2.GE.0.)THEN
            NOUTP=NOUTP+1
            XXX(NOUTP)=XX(PP2)
            YYY(NOUTP)=YY(PP2)
            ZZZ(NOUTP)=ZZ(PP2)
C            PRINT*,'                   NOUTP=',NOUTP
          ELSE
            FLAG=.TRUE.
          ENDIF
          PP1=PP2
          PUIPP1=PUIPP2
10      CONTINUE
 
        IF(FLAG)THEN
          IF(NOUTP.EQ.0)RETURN
          N=NOUTP
          DO 101 M=1,N
            XX(M)=XXX(M)
            YY(M)=YYY(M)
            ZZ(M)=ZZZ(M)
101       CONTINUE
        ENDIF
100   CONTINUE
 
      SAVF(1)=FCLIP
      SAVF(2)=FCLIP3
      SAVF(3)=FCLIPZ
cx      CALL CLIP(.FALSE.)
      FCLIP=.FALSE.
      CALL CLIP3(.FALSE.,.FALSE.)
cx      IF(SAVF(1))CALL CLIPHD(.TRUE.)
C      PRINT*,'   POLY3F: ON TRACE',N,' SOMMETS'
C
      DO 44 I=1,N
        POIN(1)=XX(I)
        POIN(2)=YY(I)
        POIN(3)=ZZ(I)
        POIN(4)=1.
C       ON REPASSE DANS LE REPERE UTILISATEUR
        CALL TRSFO1(POIN,MAT1)
        XX(I)=POIN(1)
        YY(I)=POIN(2)
        ZZ(I)=POIN(3)
44    CONTINUE
 
      IF(IFLAG.EQ.0.OR.IFLAG.EQ.2)THEN
        IF(N.GT.2)THEN
          IF(CFAC.GE.0)CALL LIGH3(-1,-1,CFAC)
          CALL DEBFAC(0)
          CALL MOV3TO(XX(1),YY(1),ZZ(1))
          DO 6 I=2,N
            CALL LIN3TO(XX(I),YY(I),ZZ(I))
6         CONTINUE
          CALL LIN3TO(XX(1),YY(1),ZZ(1))
          CALL FINFAC   
        ENDIF
      ENDIF
      IF(IFLAG.EQ.1.OR.IFLAG.EQ.2)THEN
        IF(CCONT.GE.0)CALL LIGH3(-1,-1,CCONT)
        CALL MOV3TO(XX(1),YY(1),ZZ(1))
        DO 7 I=2,N
          CALL LIN3TO(XX(I),YY(I),ZZ(I))
7       CONTINUE
        CALL LIN3TO(XX(1),YY(1),ZZ(1))
      ENDIF
cx      CALL CLIP(SAVF(1))
      FCLIP=SAVF(1)
      CALL CLIP3(SAVF(2),SAVF(3))
      END
