      SUBROUTINE CONSTR(M,MAI4,MAI5,NDLA,MAI6,NTYNOE,ITA1,INDI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CONSTRUCTION DES TABLEAUX ITA1 ET INDI DE LA S.D. TYNO
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  MAI4,MAI5,NDLA,MAI6 : MEME SIGNIFICATION QUE DANS MAIL
C  NTYNOE : NOMBRE DE TYPES DE NOEUDS
C  PARAMETRES DE SORTIE :
C  --------------------
C  ITA1 : TABLEAU DONNANT POUR TOUTES LES INCONNUES DES TYPES DE NOEUDS
C        - LE NUMERO DE L'INCONNUE VARIATIONNELLE
C        - LE NOMBRE DE D.L ASSOCIES
C        - LEUR NEMONIQUE
C  INDI : TABLEAU DONNE L'INDICE DANS ITA1 DU DERNIER
C         ELEMENT CONCERNANT LE (I-1) EME TYPE DE NOEUD
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA ROTTMAN    ** INRIA **  SEPTEMBRE 1977
C  ...................................................................
      CHARACTER*4 MNEMON
      DIMENSION M(*),MAI4(*),MAI5(*),NDLA(*),ITA1(*),INDI(*),MAI6(*)
C     ---   INITIALISER LE TABLEAU   INDI   ---
      NTYNO1=NTYNOE+1
      DO 1 I=1,NTYNO1
         INDI(I)=0
    1 CONTINUE
      NSOM=0
      N=0
      NTA=0
C     ---   BOUCLE SUR LES TYPES DE NOEUDS   ---
      DO 2  NTY=1,NTYNOE
         N1MIN=N+1
         N=N+MAI4(NTY)
         N1MAX=N
         DO 3 J=N1MIN,N1MAX
            NTA =NTA +1
            ITA1(NTA)=MAI5(J)
            NTA=NTA+1
            ITA1(NTA)=NDLA(J)
            N2MIN=NSOM+1
            NSOM=NSOM+NDLA(J)
            N2MAX=NSOM
            DO 4 JJ=N2MIN,N2MAX
               NTA=NTA+1
               ITA1(NTA)=MNEMO(MAI6(JJ),MNEMON,0)
    4       CONTINUE
    3    CONTINUE
         INDI(NTY+1)=NTA
    2 CONTINUE
      END
