      SUBROUTINE CMPLMN(X,Y,NB,M)
      INTEGER M,NB
      REAL X(M),Y(M)
C     NB=NOMBRE DE POINT INITIAUX
C     M= NOMBRE DE POINTS ATTENDU : M>NBCB
C
      INTEGER NBCB,NBINS,I,J,INDEX
      REAL D,DMAX,XNEW,YNEW
C
      NBCB=NB
      NBINS=M-NBCB
      DO 1080 I=1,NBINS
        DMAX=-1.
        DO 1082 J=1,NBCB-1
          D=(X(J)-X(J+1))**2 + (Y(J)-Y(J+1))**2
          IF(D.GT.DMAX)THEN
            DMAX=D
            INDEX=J
          ENDIF
1082    CONTINUE
C       INSERER UN POINT AU MILIEU DU COTE LE PLUS LONG(APRES INDEX)
        XNEW=(X(INDEX)+X(INDEX+1))/2.
        YNEW=(Y(INDEX)+Y(INDEX+1))/2.
        INDEX=INDEX+1
        J=NBCB
1083    CONTINUE
        X(J+1)=X(J)
        Y(J+1)=Y(J)
        IF(J.GE.INDEX)THEN
          J=J-1
          GOTO 1083
        ENDIF
        X(INDEX)=XNEW
        Y(INDEX)=YNEW
        NBCB=NBCB+1
1080  CONTINUE
      END
