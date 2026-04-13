      SUBROUTINE DRCR1D(MUDL,A,B0,NTDL,NDSM,NIVEAU,
     +                  B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. DRCR1D
C                    ---------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: DESCENTE ET/OU REMONTEE D UN SYSTEME LINEAIRE FACTORISE SOUS
C ---- LA FORME  A * B = L * D * TL * B = B0 DITE DE CROUT
C      L EST UNE MATRICE TRIANGULAIRE INFERIEURE A DIAGONALE UNITE
C      D EST UNE MATRICE DIAGONALE INVERSIBLE
C      STOCKEES SOUS FORME PROFIL DANS A
C      CRMC1D DOIT ETRE EXECUTE AVANT.
C      VERSION REELLE DOUBLE PRECISION
C
C PARAMETRES D ENTREE:
C --------------------
C MUDL   : POINTEUR SUR CHAQUE COEFFICIENT DIAGONAL DE A
C          MUDL(1) = 0 , MUDL(I+1) = ADRESSE DANS A DU I-EME COEFFICIENT
C                                    DIAGONAL SI A NON DIAGONALE
C                      , MUDL( 2 ) = NBRE TOTAL DE D.L. SI A DIAGONALE
C A      : MATRICE L,D RESULTATS DE LA FACTORISATION DE CROUT
C          ISSUE DE L EXECUTION DE CRMC1D
C B0     : TABLEAU B0(NDSM,NTDL) DES NDSM SECONDS MEMBRES
C NTDL   : ORDRE DE LA MATRICE A
C NDSM   : NOMBRE DE SECONDS MEMBRES
C NIVEAU : 0  TL*B=B0 REMONTEES SEULEMENT VALABLE SI B=B0 SINON ERREUR
C          1  L *B=B0 DESCENTES SEULEMENT
C          2  L*D*X=B0 DESCENTES ET PRODUITS DIAGONAUX
C          3  L*D*TL*B=B0 RESOLUTIONS TOTALES
C          4  D*TL*B=B0 PRODUITS DIAGONAUX ET REMONTEES
C                       SEULEMENT VALABLE SI B0 = B EN ENTREE
C
C PARAMETRE DE SORTIE:
C --------------------
C B      : TABLEAU B(NDSM,NTDL) DES SOLUTIONS
C          SI NIVEAU =0 OU 4 B0 ET B DOIVENT ETRE IDENTIQUES A L APPEL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET LAN189 PARIS SEPTEMBRE 1977
C ......................................................................
      DOUBLE PRECISION S,A,B,B0
      DIMENSION A(*),B(*),B0(*),MUDL(*)
C
      IF(MUDL(2).NE.1) GOTO 1000
C
C     MATRICE NON DIAGONALE
C     ---------------------
C
C     LES DESCENTES
C     -------------
C
      IF(NIVEAU.EQ.0) GOTO 29
      IF(NIVEAU.EQ.4) GOTO 31
      JA=1
           DO 1 JP=1,NTDL
           IAU2=MUDL(JP+1)-MUDL(JP)-1
           JPMI=JP-IAU2
           IB0=(JPMI-1)*NDSM
           JA0=JA
                DO 21 NC=1,NDSM
                S=0.D0
                JA=JA0
                IB=IB0+NC
                IF(IAU2) 4,4,5
    5                DO 3 NOED=1,IAU2
                     S=S+A(JA)*B(IB)
                     JA=JA+1
                     IB=IB+NDSM
    3                CONTINUE
    4           B(IB)=B0(IB)-S
   21           CONTINUE
           JA=JA+1
    1      CONTINUE
      IF(NIVEAU.EQ.1) GOTO 100
C
C     D*Z=Y
C     -----
C
   31 IB=0
           DO 39 JP=1,NTDL
           JA=MUDL(JP+1)
           S=1.D0/A(JA)
                 DO 40 NC=1,NDSM
                 IB=IB+1
                 B(IB)=B(IB)*S
   40            CONTINUE
   39      CONTINUE
      IF(NIVEAU.EQ.2) GOTO 100
C
C     LES REMONTEES
C     -------------
C
   29 JP1=NTDL+1
      IB=JP1
      IA=MUDL(JP1)+1
         DO 6 JP=1,NTDL
         JP1=JP1-1
         IAU=MUDL(JP1+1)-MUDL(JP1)-1
         IA=IA-1
         IB=IB-1
         IBN=(IB-1)*NDSM
         IF(IAU) 6,6,8
    8    IB0=IBN+NDSM+1
              DO 9 IAU2=1,IAU
              IA=IA-1
              S=A(IA)
              IBB=IB0
                   DO 10 NC=1,NDSM
                   B(IBN)=B(IBN)-B(IBB-NC)*S
                   IBN=IBN-1
   10              CONTINUE
    9         CONTINUE
    6    CONTINUE
C
  100 RETURN
C
C     MATRICE DIAGONALE
C     -----------------
C
 1000 CALL AXEBDD(NTDL,NDSM,A,B0, B)
      END
