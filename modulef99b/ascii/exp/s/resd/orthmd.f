      SUBROUTINE ORTHMD(NTDL,ADRB,B,NCODSB,VPI,NCI,VP,NC,V,W,EIGV,R,
     +NSMA,NHYP,LPAGE,NFHB)
C **********************************************************************
C                            ORTHMD
C **********************************************************************
C BUT  : B-ORTHONORMALISATION DES VECTEURS DE VP PAR RAPPORT A EUX-MEMES
C ---    ET AUX VECTEURS DE VPI.   RESULTAT DANS R
C        VERSION DOUBLE PRECISION
C        B EST ICI SOUS FORME 'HYMA'
C        SI UN VECTEUR EST NUL APRES ORTHONORMALISATION TOUTES LES
C        VALEURS ET VECTEURS PROPRES SONT DECALES.LA DERNIERE VALEUR
C        PROPRE EST FIXEE A 1.E-30 ET LE VECTEUR ASSOCIE EST GENERE DE
C        FACON ALEATOIRE
C PARAMETRES D ENTREE :
C -------------------
C NTDL   : ORDRE DE LA MATRICE B
C ADRB   : MATRICE DES ADRESSES DE B
C B      : UNE PAGE DE B
C NCODSB : NO DE CODE DE STOCKAGE DE B
C VPI,NCI: VECTEURS B-ORTHONORMALISES ET LEUR NBRE
C VP,NC  : VECTEURS A B-ORTHONORMALISER ET LEUR NBRE
C V,W    : TABLEAUX AUXILIAIRES
C PARAMETRES-RESULTAT :
C -------------------
C EIGV   : LES VALEURS PROPRES
C R      : LES NC VECTEURS B-ORTHONORMALISES
C PROGRAMMEUR : P. VAN INGELANDT    LILLE I   91 92 22
C **********************************************************************
      INTEGER ADRB
      DOUBLE PRECISION S,B,VPI,VP,V,W,EIGV,R
      DIMENSION ADRB(*),B(*),VPI(NCI,NTDL),VP(NC,NTDL),R(NC,NTDL),V(*),
     +W(*),EIGV(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT('0ORTHMR:',I5,'-EME VECTEUR DE NORME ',G15.6,'<1.E-15 APRES
     + M-ORTHONORMALISATION.REGENERATION ALEATOIRE'/)
      N1=1
        DO 1 J=1,NC
   16   JJ=J-1
         DO 2 L=1,NTDL
        V(L)=VP(J,L)
    2 CONTINUE
        CALL APBHMD(NCODSB,ADRB,B,V,1,NSMA,NHYP,LPAGE,NFHB,W,NTDL)
        IF(NCI.LE. 0) GOTO 6
        DO 3 I=1,NCI
        S=0.D0
          DO 4 L=1,NTDL
      S=S+VPI(I,L)*W(L)
    4      CONTINUE
           DO 5 L=1,NTDL
           V(L)=V(L)-S*VPI(I,L)
    5      CONTINUE
    3    CONTINUE
    6    IF(JJ.EQ.0) GOTO 10
         DO 7 I=1,JJ
         S=0.D0
           DO 8 L=1,NTDL
           S=S+R(I,L)*W(L)
    8   CONTINUE
            DO 9 L=1,NTDL
            V(L)=V(L)-S*R(I,L)
    9       CONTINUE
    7    CONTINUE
   10   CALL APBHMD(NCODSB,ADRB,B,V,1,NSMA,NHYP,LPAGE,NFHB,W,NTDL)
        S=0.D0
           DO 11 L=1,NTDL
           S=S+V(L)*W(L)
   11      CONTINUE
          IF(S.GT.1.D-30) GOTO 17
          WRITE (IMPRIM,100) J,S
           IF(J.EQ.NC)GOTO 14
           JJ=J+1
           DO 12 I=JJ,NC
           EIGV(I-1)=EIGV(I)
             DO 13 L=1,NTDL
              VP(I-1,L)=VP(I,L)
   13       CONTINUE
   12     CONTINUE
   14   EIGV(NC)=1.D-30
       N1=N1+2
       CALL ALEAD(N1,NTDL,V)
           DO 15 L=1,NTDL
              VP(NC,L)=V(L)
   15     CONTINUE
       GOTO 16
   17  S=DSQRT(S)
         DO 18 L=1,NTDL
         R(J,L)=V(L)/S
   18    CONTINUE
    1 CONTINUE
      END
