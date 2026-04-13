      SUBROUTINE DERF1R(A,B,NOEFF,NIVO,NDCC)
C ******************************************************
C *                                                    *
C *   SOUS-PROGRAMME DERF1R                            *
C *   ---------------------                            *
C *                                                    *
C ******************************************************
C
C CE SOUS PROGRAMME EST APPELLE PAR DEREFR
C ..........................................................
C ..........................................................
C
C BUT :
C ----
C        DESCENTE ET REMONTEE
C        SYSTEME LINEAIRE,MATRICE SYMETRIQUE,PLEINE
C -----------------------------------------------------------------
C  LES PARAMETRES:
C  ---------------
C      A     : MATRICE SYMETRIQUE,PLEINE,SEULE LA PARTIE TRIANGULAIRE
C              SUPERIEURE EST STOCKEE DE GAUCHE A DROITE
C      B     : SECOND MEMBRE DU SYSTEME EN ENTREE
C              SOLUTION EN SORTIE
C      NOEFF : NOMBRE DE NOEUDS FRONTIERE
C      NIVO  : NO DE NIVEAU
C                1:DESCENTE SEULEMENT
C                2:REMONTEE SEULEMENT
C                3:DESCENTE ET REMONTEE
C      NDCC  : NOMBRE DE CAS DE CHARGE(SECONDS MEMBRES)
C --------------------------------------------------------------------
C PROGRAMMEUR:MARINA VIDRASCU    **** IRIA ****
C -1978
C --------------------------------------------------------------------
C
       DOUBLE PRECISION SA
      DIMENSION A(*),B(NDCC,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFIL(3)
10000 FORMAT( ' VECTEUR B '//(4(' B(',I3,',',I3,')=',G15.7)))
      IF(NIVO.EQ.2) GO TO 10
C
C  DESCENTE
C  --------
C  PREMIER TERME
C
      DO 1 N=1,NDCC
           B(N,1)=B(N,1)/A(1)
    1 CONTINUE
C  LES AUTRES
C
      DO 2 I=2,NOEFF
           I1=I-1
           DO 3 N=1,NDCC
                SA=0.D0
                DO 4 J=1,I1
                     SA=SA+DBLE(B(N,J))*DBLE(A(I*(I-1)/2+J))
    4           CONTINUE
                B(N,I)=(B(N,I)-SA)/A(I*(I+1)/2)
    3      CONTINUE
    2 CONTINUE
      IF(IMPRE.GT.6) WRITE (IMPRIM,10000) (I,(N,B(N,I),N=1,NDCC)
     +              ,I=1,NOEFF)
      IF(NIVO.EQ.1) RETURN
   10 CONTINUE
C
C REMONTEE
C --------
C PREMIER TERME
C
      DO 5 N=1,NDCC
           B(N,NOEFF)=B(N,NOEFF)/A(NOEFF*(NOEFF+1)/2)
    5 CONTINUE
C
C  LES AUTRES
C
      DO 6 I=2,NOEFF
           II=NOEFF-I+1
           I1=II+1
           DO 7 N=1,NDCC
                SA=0.D0
                DO 8 J=I1,NOEFF
                     SA=SA+DBLE(B(N,J))*DBLE(A(J*(J-1)/2+II))
    8           CONTINUE
                B(N,II)=(B(N,II)-SA)/A(II*(II+1)/2)
    7      CONTINUE
    6 CONTINUE
      IF(IMPRE.GT.6) WRITE (IMPRIM,10000) (I,(N,B(N,I),N=1,NDCC)
     +              ,I=1,NOEFF)
      END
