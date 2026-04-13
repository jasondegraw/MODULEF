      SUBROUTINE RBWHSV(R,B,W,H,S,V)
      REAL R,B,W,H,S,V
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT :  CONVERTI UNE COULEUR DECRITE EN RBW EN HSV
C  RBW : Posede 3 axes: (Red,green) (Blue,yellow) (White,black)
C        Les coordonnees sur ces 3 axes varient entre -1. et 1.
c        0, 0, 0  --> grey
c        1, 0, 0  --> red    
c        0, 1, 0  --> blue
c        0, 0, 1  --> white
c       -1, 0, 0  --> green
c        0,-1, 0  --> yellow
c        0, 0,-1  --> black
c        1, 1, 0  --> magenta
c        1,-1, 0  --> orange
c       -1,-1, 0  --> chartreuse
c       -1, 1, 0  --> cyan
c        X, Y, 1  --> color_light
c        X, Y,-1  --> color_dark
C  Voir:  Computer&Graphics 1993  Vol17 No5 pages 597-602   
C                THE RBW COLOR MODEL
C                  Ken W. SHIRRIFF
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION F,C,T
       
      IF(R.EQ.0..AND.B.EQ.0.)THEN
C       UNDEFINED
        H=0.     
      ELSE
        IF(ABS(B).GT.ABS(R))THEN
          F=1.-ABS(R/B)
        ELSE
          F=ABS(B/R)-1.
        ENDIF
        IF(R.GE.0..AND.B.LE.0.)THEN
          H=0.5+F/2.
        ELSEIF(R.LE.0..AND.B.LE.0.)THEN
          H=1.5-F/2.
        ELSEIF(R.LE.0..AND.B.GE.0.)THEN
          H=3.+F
        ELSEIF(R.GT.0..AND.B.GE.0.)THEN
          H=5.-F
        ENDIF
        H=H/6.
      ENDIF
      C=MAX(ABS(R),ABS(B))
      IF(W.GE.0.)THEN
        V=(W+1.+C*(1.-W))/2.
        T=C*(2.-W)/2.
      ELSE
        V=(W+1.+C)/2.
        T=C*(2.+W)/2.
      ENDIF
      IF(V.EQ.0.)THEN
        S=0.
      ELSE
        S=T/V
      ENDIF
      END
