      SUBROUTINE POLY2(X,Y,NB)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  TRACE D'UNE COURBE ( X(I),Y(I),I=1,NB )
C   ---
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER NB
      REAL X(NB),Y(NB)
      REAL MINIX,MAXIX,MINIY,MAXIY,XMIN,XMAX,YMIN,YMAX
      INTEGER I
      MINIX = X(1)
      MAXIX = X(1)
      MINIY = Y(1)
      MAXIY = Y(1)
      DO 2 I=2,NB
         MINIX = MIN(MINIX,X(I))
         MAXIX = MAX(MAXIX,X(I))
         MINIY = MIN(MINIY,Y(I))
         MAXIY = MAX(MAXIY,Y(I))
2     CONTINUE
      CALL INQMSQ(XMIN,XMAX,YMIN,YMAX)
      IF ( MINIX.GE.XMAX .OR. MAXIX.LE.XMIN
     &   .OR. MINIY.GE.YMAX .OR. MAXIY.LE.YMIN ) THEN
C        REJET COMPLET
      ELSE
         CALL MOV2TO(X(1),Y(1))
         DO 1 I=2,NB
            CALL LIN2TO(X(I),Y(I))
1        CONTINUE
      ENDIF
      END
