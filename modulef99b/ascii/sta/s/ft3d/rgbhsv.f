      SUBROUTINE RGBHSV(RR,GG,BB,H,S,V)
      REAL RR,GG,BB,H,S,V
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT :  CONVERTI UNE COULEUR DECRITE EN RVB EN HSV
C         H=0   --> ROUGE
C         H=1/3 --> VERT
C         H=2/3 --> BLEU
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL R,G,B,R1,B1,G1,X,VX,EPS
      PARAMETER(EPS=5.0E-6)
       
      R=MIN(MAX(RR,0.),1.)
      G=MIN(MAX(GG,0.),1.)
      B=MIN(MAX(BB,0.),1.)
      H=0.
      V=MAX(R,G,B)
      S=0.
      IF(V.LE.EPS)RETURN
      X=MIN(R,G,B)
      VX=V-X
      IF(VX.LE.EPS)RETURN
      S=VX/V
      IF(S.LE.EPS)RETURN
      R1=(V-R)/VX
      G1=(V-G)/VX
      B1=(V-B)/VX
      IF(R.EQ.V) THEN
        IF(G.EQ.X)THEN
          H=5.+B1
        ELSE
          H=1.-G1
        ENDIF
      ELSEIF(G.EQ.V) THEN
        IF(B.EQ.X) THEN
          H=1.+R1
        ELSE
          H=3.-B1
        ENDIF
      ELSE
        IF(R.EQ.X) THEN
          H=3.+G1
        ELSE
          H=5.-R1
        ENDIF
      ENDIF
      H=H/6.
      IF(H.GE.1.-EPS)H=0.
      END
