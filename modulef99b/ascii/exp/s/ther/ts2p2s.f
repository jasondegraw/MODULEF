      SUBROUTINE TS2P2S(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     &                   X,Y,SUR,LSUR,POIN,LPOIN,NOREF,NDSM,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. TS2P2S
C                     -----------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  : CALCUL DU SECOND MEMBRE ELEMENTAIRE THERMIQUE
C   ---    INTERPOLATION LAGRANGE DEGRE 2
C   PARAMETRE D ENTREE :
C   -------------------
C   NOCAL  : 1 POUR LE PREMIER PASSAGE, 2 POUR LE DEUXIEME APPEL
C   NOTEL  :>0 ISOTROPE
C           <0 ANISOTROPE
C   NMMAST : NOMBRE DE MOTS DU SECOND MEMBRE
C   NTYTA  : TYPE DU TABLEAU
C   NINDI  : NOMBRE DE CES INDICES
C   NSTOC  : -1  TABLEAU NON SYMETRIQUE
C   X,Y    : COORDONNEES DES POINTS DE  L ELEMENT
C   NOREF  : TABLEAU DES NUMEROS DES FRONTIERES
C   SUR,POIN : TABLEAUX CONTENANT LES DONNEES
C   LSUR,LPOIN : LONGUEUR DE SUR ET POIN
C      SI NDIM=2  SUR CONTIENT LES VALEURS DE F POUR CHAQUE CAS DE
C      CHARGE SOIT F(1,1)....F(NDSM,1),F(1,2)....F(NDSM,2).
C                 ARET  : LES SECONDS MEMBRES SUR LA FRONTIERE
C   NDSM  : NOMBRE DE CAS DE CHARGES
C   PARAMETRE RESULTAT :
C   -------------------
C   BE    : SECOND MEMBRE ELEMENTAIRE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : FAVIE J.M. BERNARD D. (LEPT-ENSAM 1991)
C  ................................................................
      DIMENSION BE(NDSM,*),X(*),Y(*),SUR(*),POIN(NDSM,*),NOREF(*)
      COMMON/THELA0/IN1,IN2,INDICA,IN3,S21,NWW(1019)
      COMMON/AZITA/IEAZIT
      IEAZIT=1
C
      NMMAST  = 3*NDSM
      NSTOC   = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI   = 2
      NTYTA   = 2
      LSUR=  NDSM*3 + 4
      LPOIN   =  NDSM
      RETURN
    2 CONTINUE
      IF(INDICA) 3,3,4
    3 S21 =SQRT((X(2)-X(1))*(X(2)-X(1))+(Y(2)-Y(1))*(Y(2)-Y(1)))
      IS=3*NDSM
      INDICA = 1
C
C    -- CALCUL DANS LE CAS GENERAL  --
C
    4 DO 6 N=1,NDSM
      BE(N,1)= S21/30.*(
     &         SUR(N)*(4.-5./4.*SUR(IS+1)-9./8.*SUR(IS+2))+
     &         SUR(N+NDSM)*(-1.+5./4.*SUR(IS+1)-9./8.*SUR(IS+2))+
     &         SUR(N+2*NDSM)*(2.-3.*SUR(IS+2)))
      BE(N,2)= S21/30.*(
     &         SUR(N)*(-1.-5./4.*SUR(IS+1)-9./8.*SUR(IS+2))+
     &         SUR(N+NDSM)*(4.+5./4.*SUR(IS+1)-9./8.*SUR(IS+2))+
     &         SUR(N+2*NDSM)*(2.-3.*SUR(IS+2)))
      BE(N,3)= S21/30.*(
     &         SUR(N)*(2.+5.*SUR(IS+3)+9./2.*SUR(IS+4))+
     &         SUR(N+NDSM)*(2.-5.*SUR(IS+3)+9./2.*SUR(IS+4))+
     &         SUR(N+2*NDSM)*(16.+12.*SUR(IS+4)))
    6 CONTINUE
C
C    -- CALCUL DANS LE CAS DE CONDITIONS AUX LIMITES MIXTES --
C
      IF( NOREF(1) ) 9,9,7
    7 DO 8 N=1,NDSM
         BE(N,1) = BE(N,1) - POIN(N,1)
    8    CONTINUE
C
    9 IF( NOREF(2) ) 12,12,10
   10 DO 11 N=1,NDSM
         BE(N,2) = BE(N,2) + POIN(N,2)
   11    CONTINUE
C
   12 CONTINUE
      END
