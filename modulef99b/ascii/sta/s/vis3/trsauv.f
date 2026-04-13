      SUBROUTINE TRSAUV
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : SAUVETAGE DU CONTEXTE D'AFFICHAGE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  E. SALTEL INRIA 1986
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 FICNOP,NOMNOP(10),FICB,NOMB(10),NOMCOO(10)
      CHARACTER*4 OUINON,CHAR4,TYPESD
      LOGICAL ITEST,ISORT
      INTEGER PILE
      DIMENSION NOPTRA(8),NZNOPO(19),NZGEOM(25),NZB(16),
     +          NFB(10),NINOPO(10),NIB(10),POIOB(3),POIVU(3),
     +          NFCOOR(10),NICOOR(10)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/ IFIL(29),IMPRE,IMPLEC,INILEC,IFI
C     ******  UTILITAIRES :
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
C     ******   OBJET :
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XFIL(60)
C     ******   FENETRES :
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C     ******   MASQUES :
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
C     ******   ZOOMS :
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
C     ******  TAILLE DU DESSIN :
      COMMON/ COMTRT /IETAI,XMIT,XMAT,YMIT,YMAT
C     ******  PILE DES NUMERO , NIVEAU ET FICHIER B :
      COMMON/ CTRQNO /NUMNO,NUMB,NINOPO,NFCOOR,NICOOR,NFB,NIB,NOPTRA,
     +                NFICBE
C     ******  PILE DES NOMS DES NOPO ET DE B :
      COMMON/ CTRQSD /NOMNOP,NOMB,NOMCOO
C     ******  CONDITIONS D'OBSERVATIONS 3D :
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     +                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     +                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
C     ******  ZOOM 3D :
      COMMON/ COMTGZ /IEZOM1,CUBE(2,3),PVUNEW(3),ALFNEW,BETNEW
C
C     COMMON DE SAUVETAGE
      COMMON/COMSAU/MEM(16),RMEM(64)
      J=0
      K=0
      J=J+1
      MEM(J)=ITERM
      DO 1 I=1,10
       J=J+1
       MEM(J)=IPAR(I)
    1 CONTINUE
      DO 2 I=1,6
        K=K+1
        RMEM(K)=XMIF(I)
    2 CONTINUE
      DO 3 I=1,6
        K=K+1
        RMEM(K)=YMIF(I)
    3 CONTINUE
      DO 4 I=1,6
        K=K+1
        RMEM(K)=XMAF(I)
    4 CONTINUE
      DO 5 I=1,6
        K=K+1
        RMEM(K)=YMAF(I)
    5 CONTINUE
      IMA=PILE(NUMBER)
      K=K+1
      RMEM(K)=XMIM(NUMBER,IMA)
      K=K+1
      RMEM(K)=YMIM(NUMBER,IMA)
      K=K+1
      RMEM(K)=XMAM(NUMBER,IMA)
      K=K+1
      RMEM(K)=YMAM(NUMBER,IMA)
      K=K+1
      RMEM(K)=XMIZ(NUMBER)
      K=K+1
      RMEM(K)=XMAZ(NUMBER)
      K=K+1
      RMEM(K)=YMIZ(NUMBER)
      K=K+1
      RMEM(K)=YMAZ(NUMBER)
      K=K+1
      RMEM(K)=XMIT
      K=K+1
      RMEM(K)=XMAT
      K=K+1
      RMEM(K)=YMIT
      K=K+1
      RMEM(K)=YMAT
      END
