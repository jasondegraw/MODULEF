      SUBROUTINE HSVRBW(HH,S,V,R,B,W)
      REAL HH,S,V,R,B,W
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT :  CONVERTI UNE COULEUR DECRITE EN HSV EN RBW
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
      DOUBLE PRECISION F,A,T,C,H

      IF(V*(2.-S).GT.1.)THEN
        A=1.5-V+V*S
        W=1.
      ELSE
        A=0.5+V
        W=-1.
      ENDIF
      T=SQRT(A*A-2.*V*S)
      C=A-T
      W=W*(2.-A-T)
      IF(C.EQ.0.)THEN
        R=0.
        B=0.
      ELSE
        H=HH*6.
        IF(H.LE.1.)THEN
          F=2.*H-1.
          R=C
          B=-C
        ELSEIF(H.LE.2.)THEN
          F=3.-2.*H
          R=-C
          B=-C
        ELSEIF(H.LE.4.)THEN
          F=H-3.
          R=-C
          B=C
        ELSEIF(H.LE.6.)THEN
          F=5.-H
          R=C
          B=C
        ENDIF
        IF(F.GE.0.)THEN
          R=(1.-F)*R
        ELSE
          B=(1.+F)*B
        ENDIF
      ENDIF
      END
