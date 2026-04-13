      SUBROUTINE TA3Q2S(P,PQ1,DP,VP,VDP,VPS,VDPS,VPVP,VDPQ1,VDPSQ1,DPQ1,
     +                  VPX,VPXQ1,NPI,NPIS,POIDS,POISMS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           SP     TA3Q2S    ( HEXA3Q2D ET HEXA3Q2C )
C           ----------------------------------------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C     BUT : CALCULE LES TABLEAUX DES VALEURS DES POLYNOMES DE BASE
C     ----  ET DES DERIVES DE CES POLYNOMES AUX POINTS DES FORMULES
C           D INTEGRATION AINSI QUE LES DIFFERENTES VALEURS
C           NUMERIQUES NE DEPENDANT QUE DE L ELEMENT FINI
C           DE REFERENCE ET NECESSAIRES AU CALCUL DES TABLEAUX
C           ELEMENTAIRES DES ELEMENTS HEXA3Q2D ET HEXA3Q2C THERMIQUE
C     TOUS CES TABLEAUX SONT EN REEL SIMPLE PRECISION
C
C     PARAMETRES D ENTREE :
C     --------------------
C     NPI      : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                SUR LE CUBE DE REFERENCE
C     NPIS     : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                SUR LE CARRE DE REFERENCE
C     POIDS    : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C     POISMS   : POIDS DE LA FORMULE D INTEGRATION SUR LE CARRE
C     P        : COEFFICIENTS DES POLYNOMES DE BASE DE Q'2(R3)
C     PQ1      : COEFFICIENTS DES POLYNOMES DE BASE DE Q1(R3)
C
C     PARAMETRES RESULTATS :
C     ---------------------
C     DP       : COEFFICIENTS DES DERIVES DES POLYNOMES
C                DE BASE DE Q'2(R3)
C     VP       : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C     VDP      : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C     VPS      : VALEURS DES POLYNOMES DE BASE DE Q'2(R2)
C                AUX POINTS D INTEGRATION
C     VDPS     : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q'2(R2)
C                AUX POINTS D INTEGRATION
C     VPVP     : VALEURS DES PRODUITS DES POL DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C     VDPQ1    : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C                AUX POINTS D INTEGRATION
C     VDPSQ1   : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R2)
C                AUX POINTS D INTEGRATION
C     DPQ1     : COEFFICIENTS DES DERIVES DES POLYNOMES
C                DE BASE DE Q1(R3)
C     VPX      : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION SUR LES FACES
C     VPXQ1    : VALEURS DES POLYNOMES DE BASE DE Q1(R3)
C                AUX POINTS D INTEGRATION SUR LES FACES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : JN RICHET LAN189 PARIS 1979
C ...................................................................
C     PS   : POLYNOMES DE BASE DE QPRIM2(R2)
C     PSQ1 : POLYNOMES DE BASE DE Q1(R2)
C     XI,YI,ZI,POIDS : COORDONNEES DES POINTS ET POIDS
C                      DE LA FORMULE D INTEGRATION SUR LE CUBE
C     NPI  : NOMBRE DE POINTS D INTEGRATION DE CETTE FORMULE
C     XIS,YIS,POISMS : COORDONNEES DES POINTS ET POIDS
C                      DE LA FORMULE D INTEGRATION SUR LE CARRE
C     NPIS : NOMBRE DE POINTS D INTEGRATION DE CETTE FORMULE
C
C N.B. TOUS LES TABLEAUX A PLUS DE 3 INDICES ONT ETE RAMENES
C A 3 INDICES PAR UN RANGEMENT 'COLONNE PAR COLONNE'
C  ...................................................................
      REAL POIDS(NPI),XI(27),YI(27),ZI(27),POISMS(NPIS),XIS(9),YIS(9),
     +     P(9,3,20),PS(3,3,8),PQ1(4,2,8),PSQ1(2,2,4),DP(27,3,20),
     +     VP(20,27),VDP(3,20,27),VPS(8,9),VDPS(2,8,9),
     +     VDPQ1(3,8,27),VDPSQ1(2,4,9),VPVP(210,27),DPQ1(8,3,8),
     +     DPSQ1(4,2,4),DPS(9,2,8),XIF(6,12),YIF(6,12),ZIF(6,12),
     +     VPX(20,9,6),VPXQ1(8,9,6)
      DATA PS/ -.25,0.,.25,0.,4*.25,0.,
     +      -.25,0.,.25,0.,-.25,2*.25,-.25,0.,
     +      -.25,0.,.25,0.,.25,-.25,.25,-.25,0.,
     +      -.25,0.,.25,0.,2*-.25,2*.25,0.,
     +      .5,0.,-.5,.5,0.,-.5,3*0.,
     +      .5,-.5,4*0.,-.5,.5,0.,
     +      .5,0.,2*-.5,0.,.5,3*0.,
     +      2*.5,4*0., 2*-.5,0./
      DATA   PSQ1 /5*.25,-.25,.25,-.25,.25,
     +        2*-.25,.25,2*.25,2*-.25 /
      DATA XI      /-.7745966692E0,  0.E0,  +.7745966692E0,
     +              -.7745966692E0,  0.E0,  +.7745966692E0,
     +              -.7745966692E0,  0.E0,  +.7745966692E0,
     +              -.7745966692E0,  0.E0,  +.7745966692E0,
     +              -.7745966692E0,  0.E0,  +.7745966692E0,
     +              -.7745966692E0,  0.E0,  +.7745966692E0,
     +              -.7745966692E0,  0.E0,  +.7745966692E0,
     +              -.7745966692E0,  0.E0,  +.7745966692E0,
     +              -.7745966692E0,  0.E0,  +.7745966692E0/
      DATA YI     /3*-.7745966692E0,3*0.E0,3*+.7745966692E0,
     +             3*-.7745966692E0,3*0.E0,3*+.7745966692E0,
     +             3*-.7745966692E0,3*0.E0,3*+.7745966692E0/
      DATA ZI     /9*-.7745966692E0,9*0.E0,9*+.7745966692E0/
      DATA XIS     /  .7745966692E0,  0.E0,  -.7745966692E0,
     +                .7745966692E0,  0.E0,  -.7745966692E0,
     +                .7745966692E0,  0.E0,  -.7745966692E0/
      DATA YIS     /3*.7745966692E0,3*0.E0,3*-.7745966692E0/
C
      DO 10 J=1,20
         DO 10 L=1,NPI
   10       VP(J,L)=VSQ2R3(P(1,1,J),XI(L),YI(L),ZI(L))
      DO 11 J=1,8
         DO 11 L=1,NPIS
   11       VPS(J,L)=VSQ2R2(PS(1,1,J),XIS(L),YIS(L))
      DO 12 J=1,20
         CALL PN3RDE(1,3,P(1,1,J),DP(1,1,J))
         CALL PN3RDE(2,3,P(1,1,J),DP(1,2,J))
         CALL PN3RDE(3,3,P(1,1,J),DP(1,3,J))
         DO 12 I=1,3
            DO 12 L=1,NPI
   12          VDP(I,J,L)=VSQ2R3(DP(1,I,J),XI(L),YI(L),ZI(L))
      DO 13 J=1,8
         CALL PN2RDE(1,3,PS(1,1,J),DPS(1,1,J))
         CALL PN2RDE(2,3,PS(1,1,J),DPS(1,2,J))
         DO 13 I=1,2
            DO 13 L=1,NPIS
   13          VDPS(I,J,L)=VSQ2R2(DPS(1,I,J),XIS(L),YIS(L))
      DO 14 J=1,8
         CALL PN3RDE(1,2,PQ1(1,1,J),DPQ1(1,1,J))
         CALL PN3RDE(2,2,PQ1(1,1,J),DPQ1(1,2,J))
         CALL PN3RDE(3,2,PQ1(1,1,J),DPQ1(1,3,J))
         DO 14 I=1,3
            DO 14 L=1,NPI
              CALL PN3RVA(2, DPQ1(1,I,J),XI(L),YI(L),ZI(L),VDPQ1(I,J,L))
   14 CONTINUE
      DO 15 J=1,4
         CALL PN2RDE(1,2,PSQ1(1,1,J),DPSQ1(1,1,J))
         CALL PN2RDE(2,2,PSQ1(1,1,J),DPSQ1(1,2,J))
         DO 15 I=1,2
            DO 15 L=1,NPIS
               CALL PN2RVA(2,DPSQ1(1,I,J),XIS(L),YIS(L),VDPSQ1(I,J,L))
   15 CONTINUE
      DO 17 I=1,20
         DO 17 J=I,20
            K=J*(J-1)/2+I
            DO 17 L=1,NPI
   17          VPVP(K,L)=VP(I,L)*VP(J,L)*POIDS(L)
C
C  XIF(J,I),YIF(J,I),ZIF(J,I) SONT LES COORDONNEES DANS
C  L HEXAEDRE DE REFERENCE DE L IMAGE SUR LA J-EME FACE
C  DES POINTS D'INTEGRATION DANS LE CARRE DE REFERENCE
C  PAR LA TRANSFORMATION QUI ENVOIE LE CARRE DE REFERENCE
C  SUR LA J-EME FACE TRAITEE
C
    2 DO 20 L=1,NPIS
         XIF(1,L)=-YIS(L)
         YIF(1,L)=-XIS(L)
         ZIF(1,L)=-1.E0
         XIF(2,L)=-1.E0
         YIF(2,L)=-YIS(L)
         ZIF(2,L)=-XIS(L)
         XIF(3,L)=-XIS(L)
         YIF(3,L)=-1.E0
         ZIF(3,L)=-YIS(L)
         XIF(4,L)=-XIS(L)
         YIF(4,L)=-YIS(L)
         ZIF(4,L)=1.E0
         XIF(5,L)=1.E0
         YIF(5,L)=-XIS(L)
         ZIF(5,L)=-YIS(L)
         XIF(6,L)=XIS(L)
         YIF(6,L)=1.E0
         ZIF(6,L)=-YIS(L)
   20 CONTINUE
      DO 21 NF=1,6
         DO 21 L=1,NPIS
            DO 22 J=1,20
               VPX(J,L,NF)=VSQ2R3(P(1,1,J)
     +                    ,XIF(NF,L),YIF(NF,L),ZIF(NF,L))
   22       CONTINUE
            DO 24 J=1,8
               CALL PN3RVA(2,PQ1(1,1,J),XIF(NF,L),YIF(NF,L),ZIF(NF,L),
     +             VPXQ1(J,L,NF))
   24       CONTINUE
   21  CONTINUE
      END
