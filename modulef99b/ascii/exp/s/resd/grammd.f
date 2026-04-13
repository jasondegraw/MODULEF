      SUBROUTINE GRAMMD(NOEIGV,VV,NCODST,MUB,B,NTDL,  V,W)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                 S.P. GRAMMD
C                ---------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : B-ORTHONORMALISATION DE GRAMM-SCHMIDT DU VECTEUR V
C ----- A PARTIR DE W=B*V PAR RAPPORT AUX NOEIGV-1 ERS VECTEURS DE VV
C         VERSION DOUBLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C NOEIGV : NOEIGV-1 VECTEURS DE VV SERVENT A L OTHONORMALISATION
C VV     : LES VECTEURS
C NCODST : CODE STOCKAGE DE B  0 DIAGONALE,1 SYMETRIQUE PROFIL
C                              -1 NON SYMETRIQUE PROFIL
C MUB    : POINTEUR SUR LES COEFF DIAGONAUX DE B
C B      : MATRICE PROFIL OU DIAGONALE
C NTDL   : DIMENSION DE V,W,VV(NTDL,.)
C
C PARAMETRES D ENTREE MODIFIES EN SORTIE :
C ----------------------------------------
C V      : VECTEUR INITIAL, B-ORTHONORMALISE EN SORTIE
C W      : B*V EN ENTREE ET EN SORTIE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN 189 ET IRIA PARIS OCTOBRE 1978
C ......................................................................
      DOUBLE PRECISION VV,B,V,W,X,DSQRT
      DIMENSION VV(NTDL,*),MUB(*),B(*),V(*),W(*)
C
      NV=NOEIGV-1
      IF(NV.EQ.0) GOTO 10
C
C     B-ORTHOGONALISATION AUX NV VECTEURS DE VV
C
            DO 1 K=1,NV
            X=0.D0
                 DO 2 I=1,NTDL
                 X=X+W(I)*VV(I,K)
    2            CONTINUE
                 DO 3 I=1,NTDL
                 V(I)=V(I)-X*VV(I,K)
    3            CONTINUE
    1       CONTINUE
C
C     B-NORMALISATION DE V ET W
C
   10 CALL APBEBD(NCODST,MUB,B,V,1,NTDL, W)
      X=0.D0
            DO 11 I=1,NTDL
            X=X+W(I)*V(I)
   11       CONTINUE
      X=DSQRT(1.D0/X)
            DO 12 I=1,NTDL
            V(I)=V(I)*X
            W(I)=W(I)*X
   12       CONTINUE
C
      END
