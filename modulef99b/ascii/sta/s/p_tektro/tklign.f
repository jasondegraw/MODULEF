      SUBROUTINE TKLIgn(IX,IY,EPAIS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRACE D'UN TRAIT SI EPAISSEUR = 1 PIXEL, D'UN POLYGONE SINON
C IN  : IX(2) : ABSCISSES EN U.E.
C       IY(2) : ORDONNEES EN U.E.
C       EPAIS : EPAISSEUR DU TRAIT EN U.E.
C ..................................................................
      INTEGER IX(2),IY(2),EPAIS
      INTEGER X(4),Y(4)
      REAL CX,CY,CX1,CY1,AY,AX,HH
      character BUFFE1*5,BUFFE2*5,ESC*1
C
      ESC = CHAR(27)
      AX = IX(2)-IX(1)
      AY = IY(2)-IY(1)
      HH = SQRT(AX*AX+AY*AY)
      IF( HH.EQ.0. ) RETURN
      if( EPAIS.le.1 ) then
C       ON TRACE UN TRAIT NORMAL
        CALL CONVXY(IX(1),IY(1),NC1,BUFFE1)
        CALL WRITEK( ESC//'LF'//BUFFE1(1:NC1) )
        CALL CONVXY(IX(2),IY(2),NC1,BUFFE1)
        CALL WRITEK( ESC//'LG'//BUFFE1(1:NC1) )
      else
C       ON REMPLIT UN POLYGONE
        HX = - AY / HH
        HY =   AX / HH
        CX = IX(1) - EPAIS * HX * .5
        CY = IY(1) - EPAIS * HY * .5
        X(1) =   MAX( 0 , MIN(4095,INT(CX)) )
        Y(1) =   MAX( 0 , MIN(3131,INT(CY)) )
        CX1 = CX + AX
        CY1 = CY + AY
        X(2) =   MAX( 0 , MIN(4095,INT(CX1)) )
        Y(2) =   MAX( 0 , MIN(3131,INT(CY1)) )
        CX = IX(1) + EPAIS * HX * .5
        CY = IY(1) + EPAIS * HY * .5
        X(4) =   MAX( 0 , MIN(4095,INT(CX)) )
        Y(4) =   MAX( 0 , MIN(3131,INT(CY)) )
        CX1 = CX + AX
        CY1 = CY + AY
        X(3) =   MAX( 0 , MIN(4095,INT(CX1)) )
        Y(3) =   MAX( 0 , MIN(3131,INT(CY1)) )
        CALL CONVXY(X(1),Y(1),NC1,BUFFE1)
        CALL WRITEK(ESC//'LP'//BUFFE1(1:NC1)//'0')
        DO 1 I = 2 , 4
          CALL CONVXY(X(I),Y(I),NC1,BUFFE1)
          CALL WRITEK( ESC//'LG'//BUFFE1(1:NC1) )
 1      CONTINUE
        CALL WRITEK(ESC//'LE')
      endif
      END
