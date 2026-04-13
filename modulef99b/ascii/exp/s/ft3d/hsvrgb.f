      SUBROUTINE HSVRGB(HH,SS,VV,R,G,B)
      REAL HH,SS,VV,R,G,B
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT :  CONVERTI UNE COULEUR DECRITE EN HSV EN RVB
C         H=0   --> ROUGE
C         H=1/3 --> VERT
C         H=2/3 --> BLEU
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL XK,XM,XN,F,H,S,V
      INTEGER I
        
      IF(HH.GE.0.)THEN
        H=MOD(HH,1.)*6.
      ELSE
        H=(1.-MOD(HH,1.))*6.
      ENDIF
      I = H
      S=MIN(MAX(SS,0.),1.)
      V=MIN(MAX(VV,0.),1.)
      F=H-I
      XM=V*(1.-S)
      XN=V*(1.-S*F)
      XK=V*(1.-S*(1.-F))
      GOTO (1,2,3,4,5,6),I+1
    1 R=V
      G=XK
      B=XM
      RETURN
    2 R=XN
      G=V
      B=XM
      RETURN
    3 R=XM
      G=V
      B=XK
      RETURN
    4 R=XM
      G=XN
      B=V
      RETURN
    5 R=XK
      G=XM
      B=V
      RETURN
    6 R=V
      G=XM
      B=XN
      END
