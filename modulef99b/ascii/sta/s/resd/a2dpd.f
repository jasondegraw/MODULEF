      SUBROUTINE A2DPD (NTDL,ALFA1D,MU1,A1,
     +                       ALFA2D,MU2,A2, MU3,A3)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P.  A2DPD
C                    -------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C BUT : FORMER LA MATRICE A3 COMBINAISON LINEAIRE DES MATRICES A1 ET A2
C ----- A3 = ALFA1D * A1 + ALFA2D * A2  MATRICES STOCKEES PROFIL
C       A1 EST DIAGONALE A2 N EST PAS DIAGONALE
C
C PARAMETRES D ENTREE :
C --------------------
C NTDL  : ORDRE DES MATRICES A
C ALFA1D: COEFFICIENT REEL DOUBLE PRECISION
C MU1   : MU1(1)=0 MU1(2)=NTDL
C A1    : MATRICE DIAGONALE STOCKEE DANS UN VECTEUR
C ALFA2D: COEFFICIENT REEL DOUBLE PRECISION
C MU2   : MU2(1)=0 MU2(I+1)=ADRESSE DANS A2 DU I-EME COEFFICIENT DIAGONA
C A2    : MATRICE STOCKEE SOUS FORME PROFIL
C MU3   : MU3(1)=0 MU3(I+1)=ADRESSE DANS A3 DU I-EME COEFFICIENT DIAGONA
C A3    : MATRICE STOCKEE SOUS FORME PROFIL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS  ET IRIA NOVEMBRE 1979
C ......................................................................
      DOUBLE PRECISION ALFA1D,ALFA2D,A1,A2,A3
      DIMENSION MU1(*),A1(*),MU2(*),A2(*),MU3(*),A3(*)
C
      IA2   = 0
      IA3   = 0
      MU2I  = 0
            DO 1 I=1,NTDL
            MU2I1 = MU2(I + 1)
            L2    = MU2I1 - MU2I - 1
            IF(L2 .LE. 0) GOTO 3
C
C           LES COEFFICIENTS NON DIAGONAUX
C
                 DO 2 J=1,L2
                 IA2 = IA2 + 1
                 IA3 = IA3 + 1
                 A3(IA3) = ALFA2D * A2(IA2)
    2            CONTINUE
C
C           LE COEFFICIENT DIAGONAL I
C
    3       IA2 = IA2 + 1
            IA3 = IA3 + 1
            A3(IA3) = ALFA1D * A1(I) + ALFA2D * A2(IA2)
            MU2I = MU2I1
    1       CONTINUE
C
      END
