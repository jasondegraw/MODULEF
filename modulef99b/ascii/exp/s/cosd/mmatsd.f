      SUBROUTINE MMATSD(NFTAE,NFNDL1,NOEUD,NONEU,BER,B,AA,NDSM,M,
     +           ND,NP1)
C *********************************************************************
      DOUBLE PRECISION AA,B,BER
      DIMENSION AA(*),B(NDSM,*),BER(NDSM,*),M(*),NONEU(*)
C MULTIPLIER UNE MATRICE ELEMENTAIRE SYMETRIQUE
      READ(NFTAE) LE,L,(AA(I),I=1,L)
C BOUCLE POUR PRENDRE EN COMPTE TOUS LES BLOCS
      IMIN=1
      DO 1 I=1,NOEUD
         IMAX=IMIN+NDL(NONEU(I)+1)-NDL(NONEU(I))-1
         NIN=NDL(NONEU(I))-IMIN+1
         JMIN=IMIN
         DO 2 J=I,NOEUD
            JMAX=JMIN+NDL(NONEU(J)+1)-NDL(NONEU(J))-1
            IF(I.EQ.J) GO TO 20
C           I1,J1 INDICES DE LA MATRICE ELEMENTAIRE
C           TRAITEMENT POUR UN BLOC ET POUR SON SYMETRIQUE
C           CALCULER LA SOMME AA(I,J)*B(J)
            DO 3 I1=IMIN,IMAX
            DO 3 J1=JMIN,JMAX
            DO 3 N=1,NDSM
               BER(N,NIN+I1)=BER(N,NIN+I1)+AA(J1*(J1-1)/2+I1)*
     +         B(N,NDL(NONEU(J))-JMIN+J1+1)
C           ET LE SYMETRIQUE
               BER(N,NDL(NONEU(J))-JMIN+J1+1)=
     +         BER(N,NDL(NONEU(J))-JMIN+J1+1)+AA(J1*(J1-1)/2+I1)*
     +         B(N,NIN+I1)
    3       CONTINUE
            GO TO 700
C           CAS DES BLOCS DIAGONAUX
   20       CONTINUE
            DO 11 I1=IMIN,IMAX
            DO 11 N=1,NDSM
               DO 7 J1=IMIN,I1
                  BER(N,NIN+I1)=BER(N,NIN+I1)+AA(I1*(I1-1)/2+J1)*
     +            B(N,NIN+J1)
    7          CONTINUE
               JJ1=I1+1
               IF(JJ1.GT.IMAX) GO TO 800
               DO 8 J1=JJ1,IMAX
                  BER(N,NIN+I1)=BER(N,NIN+I1)+AA(J1*(J1-1)/2+I1)*
     +            B(N,NIN+J1)
    8          CONTINUE
  800          CONTINUE
   11       CONTINUE
  700       CONTINUE
            JMIN=JMAX+1
    2    CONTINUE
         IMIN=IMAX+1
    1 CONTINUE
      END
