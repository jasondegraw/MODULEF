      SUBROUTINE NOUNOP(M,XM,A,B,INVER,LNNF,NNF,LNDSD,NNDSD,IOPT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       S.P. NOUNOP
C                       -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : MODIFICATION DES COORDONNEES DE NOPO PAR A*X + B
C -----
C
C PARAMETRES D'ENTREE :
C ---------------------
C   M,XM        : SUPER TABLEAU M
C   A           : MATRICE DE TRANSFORMATION  ( 3 * 3 )
C   B           : SECOND MEMBRE DE LA TRANSFORMATION (NDIM)
C   INVER       : 1 SI INVERSION DE SENS DES ELEMENTS (0 SINON)
C   LNNF        : NBRE DE NUMEROS DE FRONTIERE A CHANGER
C   NNF(2*LNNF) : ANCIEN-NOUVEAU NUMERO DES FRONTIERES
C   LNDSD       : NBRE DE NUMEROS DE SOUS-DOMAINES A CHANGER
C   NNDSD(2*LNDSD) : ANCIEN-NOUVEAU NUMERO DES SOUS-DOMAINES
C   IOPT        : 0 : A =/= IDENTITE  ;  B =/= 0
C                 1 : A =   IDENTITE  ;  B =/= 0
C                 2 : A =/= IDENTITE  ;  B = 0
C                 3 : A =   IDENTITE  ;  B = 0
C ...................................................................
C   PROGRAMMEUR  : P.L. GEORGE  INRIA JUILLET 1981
C                  F.PISTRE     INRIA NOVEMBRE 1982
C ....................................................................
      DIMENSION M(*),XM(*),NNF(2,*),NNDSD(2,*),N12POI(25)
      DIMENSION NOUV(12),N12ARE(34),NTPHFA(15),IAELE(15),A(3,3),B(3),
     +          XAN(3)
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      COMMON/UNITES/LEC,IMP,UUUU(30)
      DATA N12POI/ 1,3,2,  1,4,3,2,   1,3,2,4,  1,3,2,4,6,5,
     +             1,4,3,2,5,8,7,6/
      DATA NTPHFA/ 1,3,2,4,  1,3,2,4,5, 1,3,2,4,6,5/
      DATA N12ARE/ 3,2,1,  4,3,2,1,  3,2,1,4,6,5,  3,2,1,4,6,5,9,8,7,
     +             4,3,2,1,5,8,7,6,12,11,10,9/
      DATA IAELE/ 0,3,7,11,17,  0,0,0,4,9,  0,3,7,13,22/
 1001 FORMAT(/,1X,'MATRICE DE LA TRANSFORMATION A*X + B :')
 1002 FORMAT(2X,3(G10.4,1X),3X,G10.4)
 1003 FORMAT(1X,' %% ERREUR NOUNOP : IL Y A DES NOEUDS NON POINTS')
 1004 FORMAT(/,1X,'CORRESPONDANCE ENTRE LES NUMEROS DE SOUS DOMAINES :',
     +       /,2X,'ANCIEN NUMERO ----> NOUVEAU NUMERO',/,
     +          3(I6,' --> ',I6,' ** '))
 1005 FORMAT(/,1X,'CORRESPONDANCE ENTRE LES NUMEROS DE FRONTIERES :',
     +       /,2X,'ANCIEN NUMERO ----> NOUVEAU NUMERO',/,
     +          3(I6,' --> ',I6,' ** '))
 1006 FORMAT(1X,' %% ERREUR NOUNOP : ELEMENT INCOMPATIBLE',/)
C
C    M(IANOP2+25) SERA MIS A JOUR PLUS TARD
C    --------------------------------------
      NDIM = M(IANOP2)
C
C    MODIFICATION DU TABLEAU DES COORDONNEES (NNOP4)
C    -----------------------------------------------
      NP     = M(IANOP2+21)
      NCOPNP = M(IANOP2+3)
      IF ( NCOPNP .NE. 1) THEN
         WRITE(IMP,1003)
         STOP
      END IF
      IF ( ABS(IMPRE) .GT. 1 .AND. IOPT .LT. 3) THEN
         WRITE(IMP,1001)
         DO 4 J=1,3
            WRITE(IMP,1002) (A(J,I),I=1,3),B(J)
    4    CONTINUE
      END IF
      IF (IOPT .LT. 3) THEN
         DO 9 J=1,NP
            IAD    = IANOP4+NDIM*(J-1)
            IF (IOPT .NE. 1) THEN
               DO 6 I=1,NDIM
                  XAN(I) = XM(IAD + I - 1)
                  XM(IAD+I-1) = 0.
    6          CONTINUE
               DO 7 I=1,NDIM
                  DO 7 K=1,NDIM
                     XM(IAD+I-1) = XM(IAD+I-1) + A(I,K)*XAN(K)
    7             CONTINUE
            END IF
            IF (IOPT .LT. 2) THEN
               DO 8 I=1,NDIM
                  XM(IAD+I-1) = XM(IAD+I-1) + B(I)
    8          CONTINUE
            END IF
    9    CONTINUE
      END IF
      NE   = M(IANOP2+4)
C
C    MODIFICATION DU TABLEAU DESCRIPTIF DES ELEMENTS (NNOP5)
C    -------------------------------------------------------
      IA5    = IANOP5
      IA5S   = IA5
      NDECAL = 0
      NDECAS = 0
      LNOP5  = M(IANOP2+25)
      LNOP5S = LNOP5
      NDSD   = 0
      NDSR   = 0
      IF (LNDSD .EQ. 0) GO TO 12
      IF (IMPRE.GT.1) WRITE(IMP,1004)
     +                (NNDSD(1,JJ),NNDSD(2,JJ),JJ=1,LNDSD)
   12 CONTINUE
      IF (LNNF .EQ. 0) GO TO 15
      IF ( IMPRE.GT.1 ) WRITE(IMP,1005) (NNF(1,JJ),NNF(2,JJ),JJ=1,LNNF)
   15 CONTINUE
C
      IF (LNNF .EQ. 0 .AND. LNDSD .EQ. 0 .AND. INVER .EQ. 0) RETURN
      DO 30 J=1,NE
         IA5     = IA5 + NDECAL
         IA5S    = IA5S + NDECAS
         NDECAL  = 0
         NDECAS  = 0
         NCGE    = M(IA5)
         M(IA5S) = NCGE
         NMAE    = M(IA5+1)
         NMAES   = NMAE
C
C    NOUVEAU NUMERO DE SOUS DOMAINE
C    ------------------------------
         NDSDE     = M(IA5+2)
         IF (LNDSD .EQ. 0) GO TO 155
         DO 153 JJ=1,LNDSD
            IF (NDSDE .NE. NNDSD(1,JJ)) GO TO 153
            NDSDE = NNDSD(2,JJ)
            GO TO 155
  153    CONTINUE
  155    CONTINUE
         M(IA5S+2) = NDSDE
         NDSD      = MAX0(NDSD,NDSDE)
         NNO       = M(IA5+3)
         M(IA5S+3) = NNO
C
C    TEST SUR LE TYPE DE L ELEMENT
C
         IF (NCGE.GE.8) GO TO 31
         NCGE2  = NCGE - 2
         DO 16 K=1,NNO
            KDATA = K
            IF (INVER .EQ. 1  .AND. NCGE .GT. 2 )
     +                   KDATA  = N12POI(IAELE(NCGE2)+K)
            NOUV(K) = M( IA5 + KDATA + 3)
   16    CONTINUE
         DO 17 K=1,NNO
            M( IA5S + K + 3) = NOUV(K)
   17    CONTINUE
         NARETE    = NBARET(NCGE)
         NFACE     = NBFACE(NCGE)
         NDECAL    = NDECAL + 4 + NNO
         NDECAS    = NDECAS + 4 + NNO
         M(IA5S+1) = NMAES
         IF (NMAE.EQ.0) GO TO 29
         INING  = M(IA5+NDECAL)
         ININS  = INING
         NDECAL = NDECAL + 1
         NDECAS = NDECAS + 1
C
C    MODIFICATIONS DES REFERENCES SELON INING
C    ----------------------------------------
         IF (INING.GT.1) GO TO 21
         KFLAG = 0
         DO 18 K=1,NFACE
            NREFF = M(IA5+NDECAL)
            IF (NREFF .EQ. 0 .OR. LNNF .EQ. 0) GO TO 176
            DO 174 JJ=1,LNNF
               IF (NREFF .NE. NNF(1,JJ)) GO TO 174
               NREFF = NNF(2,JJ)
               GO TO 176
  174       CONTINUE
  176       CONTINUE
            IF (NREFF.EQ.0) KFLAG = KFLAG +1
            NOUV(K) = NREFF
            NDSR    = MAX0(NDSR,NREFF)
            NDECAL  = NDECAL + 1
   18    CONTINUE
         DO 19 K=1,NFACE
            KDATA = K
            IF (INVER .EQ. 1  .AND.  NCGE .GT. 2 )
     +                    KDATA  = NTPHFA(IAELE(NCGE2+5)+K)
            M(IA5S +NDECAS) = NOUV(KDATA)
            NDECAS          = NDECAS + 1
   19    CONTINUE
         IF (KFLAG.NE.NFACE) GO TO 20
         NDECAS = NDECAS - NFACE
         ININS  = ININS + 1
         NMAES  = NMAES - NFACE
         LNOP5S = LNOP5S - NFACE
   20    CONTINUE
   21    CONTINUE
         IF (INING.GT.2) GO TO 25
         KFLAG = 0
         DO 22 K=1   ,NARETE
            NREFF = M(IA5+NDECAL)
            IF (NREFF .EQ. 0 .OR. LNNF .EQ. 0) GO TO 216
            DO 214 JJ=1,LNNF
               IF (NREFF .NE. NNF(1,JJ)) GO TO 214
               NREFF = NNF(2,JJ)
               GO TO 216
  214       CONTINUE
  216       CONTINUE
            IF (NREFF.EQ.0) KFLAG = KFLAG +1
            NOUV(K) = NREFF
            NDSR    = MAX0(NDSR,NREFF)
            NDECAL  = NDECAL + 1
   22    CONTINUE
         DO 23 K=1,NARETE
            KDATA = K
            IF (INVER .EQ. 1  .AND.  NCGE .GT. 2 )
     +                    KDATA = N12ARE(IAELE(NCGE2+10) +K)
            M(IA5S+NDECAS) = NOUV(KDATA)
            NDECAS         = NDECAS + 1
   23    CONTINUE
         IF (ININS.EQ.1) GO TO 24
         IF (KFLAG.NE.NARETE) GO TO 24
         NDECAS = NDECAS - NARETE
         ININS  = ININS + 1
         NMAES  = NMAES - NARETE
         LNOP5S = LNOP5S - NARETE
   24    CONTINUE
   25    CONTINUE
         KFLAG = 0
         DO 26 K=1,NNO
            NREFF = M(IA5+NDECAL)
            IF (NREFF .EQ. 0 .OR. LNNF .EQ. 0) GO TO 256
            DO 254 JJ=1,LNNF
               IF (NREFF .NE. NNF(1,JJ)) GO TO 254
               NREFF = NNF(2,JJ)
               GO TO 256
  254       CONTINUE
  256       CONTINUE
            IF (NREFF.EQ.0) KFLAG = KFLAG +1
            NOUV(K) = NREFF
            NDSR    = MAX0(NDSR,NREFF)
            NDECAL  = NDECAL + 1
   26    CONTINUE
         DO 27 K=1,NNO
            KDATA = K
            IF (INVER .EQ. 1  .AND.  NCGE .GT. 2 )
     +                    KDATA = N12POI(IAELE(NCGE2) + K)
            M( IA5S+NDECAS) = NOUV(KDATA)
            NDECAS          = NDECAS + 1
   27    CONTINUE
         IF (ININS.EQ.1 .OR. ININS.EQ.2 ) GO TO 28
         IF (KFLAG.NE.NNO) GO TO 28
         NDECAS = NDECAS - NNO - 1
         ININS  = ININS + 1
         NMAES  = NMAES - NNO -1
         LNOP5S = LNOP5S - NNO -1
   28    CONTINUE
         M(IA5S+1) = NMAES
         IF (NMAES.NE.0) M(IA5S+4+NNO) = ININS
   29    CONTINUE
   30 CONTINUE
      GO TO 32
C
   31 CONTINUE
      WRITE(IMP,1006)
      STOP
   32 CONTINUE
      M(IANOP2+1)  = NDSR
      M(IANOP2+2)  = NDSD
      M(IANOP2+25) = LNOP5S
      LNOP5        = LNOP5S
      END
