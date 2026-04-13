      SUBROUTINE ZOOMMO(X1,Y1,IMA)
C **********************************************************************
C      SEQUENCE DU ZOOM - DANS LES SOFT GRAPHIQUES
C **********************************************************************
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
      COMMON/ COMVRA /XMIV(10,5),XMAV(10,5),YMIV(10,5),YMAV(10,5)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      INTEGER PILE
      CHARACTER*1 CAR
      PILE(NUMBER) = PILE(NUMBER) + 1
      IF ( PILE(NUMBER) .EQ. 6 ) THEN
        PILE(NUMBER)     = 1
      END IF
      IEZOOM = 1
C     CALL GETXY(X1,Y1)
C     CALL GETXY(X2,Y2)
      CALL GETXYC(X2,Y2,CAR)
      XMID = MIN( X1,X2 )
      YMID = MIN( Y1,Y2 )
      XMAD = MAX( X1,X2 )
      YMAD = MAX( Y1,Y2 )
      XMI = XMIM(NUMBER,IMA)
      YMI = YMIM(NUMBER,IMA)
      XMA = XMAM(NUMBER,IMA)
      YMA = YMAM(NUMBER,IMA)
      CALL ZOMTRN(XMID,YMID,XMAD,YMAD,XMI,YMI,XMA,YMA)
      XMIZ(NUMBER) = XMI
      XMAZ(NUMBER) = XMA
      YMIZ(NUMBER) = YMI
      YMAZ(NUMBER) = YMA
      KK = PILE(NUMBER)
      XMIV(NUMBER,KK)=XMIZ(NUMBER)
      XMAV(NUMBER,KK)=XMAZ(NUMBER)
      YMIV(NUMBER,KK)=YMIZ(NUMBER)
      YMAV(NUMBER,KK)=YMAZ(NUMBER)
      CALL CLEAN
      END
