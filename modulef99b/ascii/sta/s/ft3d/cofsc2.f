      SUBROUTINE COFSC2(MATSC)
      REAL MATSC(4,4)
C     COEF DU SCALING 2D
C     MISE EN FORME DE LA MATRICE COORD. UTILISATEUR --> COORD. ECRAN
      include 'data_f3d.ins'
      REAL DX,DY
        
      INTEGER I,count
      
      count=0
1     CONTINUE
      DX=WITHN(1)-WITHN(2)
      DY=WITHN(3)-WITHN(4)
      IF(ONTO(2)-ONTO(1).EQ.0..OR.ONTO(4)-ONTO(3).EQ.0.)THEN
        if (idevic.eq.0) return
        CALL BUG3D(23)
        DO I=1,4
          ONTO(I)=SCREEN(I)
        ENDDO
         count=count+1
         if(count.gt.3) call bug3d(2222)
        GOTO 1
      ENDIF
      IF(DX.NE.0..AND.DY.NE.0.)THEN
        MATSC(1,1)=(ONTO(1)-ONTO(2))/DX
        MATSC(1,4)=ONTO(1)-WITHN(1)*MATSC(1,1)
        MATSC(2,2)=(ONTO(3)-ONTO(4))/DY
        MATSC(2,4)=ONTO(3)-WITHN(3)*MATSC(2,2)
      ELSE
        if (idevic.eq.0) return
        CALL BUG3D(16)
        DO I=1,4
          WITHN(I)=ONTO(I)
        ENDDO
         count=count+1
         if(count.gt.3) call bug3d(2222)
        GOTO 1
      ENDIF
      END
