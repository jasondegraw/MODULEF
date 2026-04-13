      SUBROUTINE CFACE3(M,IANOP2,IANOP4,IANOP5,IOPT,NFACE,LFACE,
     +                  NF,NT,NQ,NFF,NUME)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CREER LE TABLEAU DES FACES SP ADPNOP
C       CREER LE TABLEAU DES FACES REFEFENCEES SP RETRIN
C ---
C PARAMETRES D ENTREE :
C ---------------------
C M        : SUPER TABLEAU
C IANOP2   : ADRESSE DANS M DU TABLEAU NOP2
C IANOP5   : ADRESSE DANS M DU TABLEAU NOP5
C LFACE    : MAJORATION DE LA LONGUEUR DU TABLEAU NFACE
C IOPT     : 0 APPEL VIA ADPNOP , 1 APPEL VIA RETRIN
C PARAMETRES DE SORTIE :
C --------------------
C      SP ADPNOP
C
C NFACE    : TABLEAU DES FACES   (IPOINT,NS2,NS3,NS4,INT)
C            IPOINT = POINTEUR FACE SUIVANTE
C            NS2 < 0 SI LA FACE EST INTERNE
C                > 0 SI LA FACE EST FRONTIERE
C            NS4 = 0 SI LA FACE EST TRIANGULAIRE
C            INT = NUMERO DANS LE TYPE DE LA FACE
C NF       : NOMBRE DE FACES
C NUME(NP) : TABLEAU DES POINTEURS SUR LES SOMMETS
C
C       SP RETRIN
C NFACE    : TABLEAU DES FACES REFERENCEES  (NS1,NS2,NS3,NS4,INT)
C            NSI NUMERO DU IEME  SOMMET
C            |
C            NS4 = 0 SI LA FACE EST TRIANGULAIRE
C            INT = NUMERO DANS LE TYPE DE LA FACE
C NF       : NOMBRE DE FACES FRONTIERES
C NUME(NP) : INUTILISE DANS CE CAS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PISTRE      I.N.R.I.A.     05/01/83
C ....................................................................
      DIMENSION M(*),NONO(20),NOPOI(8),NREF(26),COOR(3,8),
     +          NFACE(5,*),NUME(*),NLF(4,6,3),NBSFE(6,3),NS(4),NSS(4)
      COMMON/UNITES/LECTEU,IMPRIM,IFU(30)
      DATA NLF /1,3,2,0, 1,4,3,0, 1,2,4,0, 2,3,4,0, 8*0,
     +          1,3,2,0, 1,4,6,3, 1,2,5,4, 4,5,6,0, 2,3,6,5, 4*0,
     +          1,4,3,2, 1,5,8,4, 1,2,6,5, 5,6,7,8, 2,3,7,6, 3,4,8,7/
      DATA NBSFE/ 3, 3, 3, 3, 0, 0,    3, 4, 4, 3, 4, 0,  6*4/
      NE     = M(IANOP2 + 4)
      NP     = M(IANOP2 + 21)
      NFMAX  = LFACE / 5
C
C    INITIALISATIONS
C    ---------------
      NFS = 0
      NFF = 0
      NT  = 0
      NQ  = 0
      DO 2 I=1,NP
         NUME(I) = 0
    2 CONTINUE
C
C    REMPLISSAGE DU TABLEAU DES FACES REFERENCEES
C    --------------------------------
      INOP5 = IANOP5
      IF (IOPT .EQ. 0) THEN
        DO 20 IE=1,NE
           CALL CLNOPO(M,M,IANOP2,IANOP4,INOP5,NCGE,NDSDE,NNO,NONO,
     +                 NPO,NOPOI,COOR,NREF)
           IF (NCGE .LT. 5) GO TO 20
           NBFE = NBFACE(NCGE)
           DO 18 I=1,NBFE
              NBSF   = NBSFE(I,NCGE-4)
              NSMAX  = 0
              ISMAX  = 0
              NS(4)  = 0
              NSS(4) = 0
              DO 10 IS=1,NBSF
                NSS(IS) = NOPOI(NLF(IS,I,NCGE-4))
                IF (NSS(IS) .LT. NSMAX) GO TO 10
                ISMAX = IS
                NSMAX = NSS(IS)
   10         CONTINUE
              DO 11 IS=1,NBSF
                IIS = ISMAX + IS - 1
                IF (IIS .GT. NBSF) IIS=IIS-NBSF
                NS(IS) = NSS(IIS)
   11         CONTINUE
              IANF = NUME(NSMAX)
              IF (IANF .NE. 0) GO TO 12
              NUME(NSMAX) = NFS + 1
              GO TO 16
   12         CONTINUE
              DO 123 II=2,NBSF
                DO 121 JJ=2,NBSF
                   IF (NS(JJ) .EQ. IABS(NFACE(II,IANF))) GO TO 123
  121           CONTINUE
                GO TO 13
  123         CONTINUE
              NFACE(2,IANF) = - NFACE(2,IANF)
              NFF = NFF - 1
              GO TO 18
   13         CONTINUE
              IANF1 = NFACE(1,IANF)
              IF (IANF1 .EQ. 0) GO TO 14
              IANF = IANF1
              GO TO 12
   14         CONTINUE
              NFACE(1,IANF) = NFS + 1
   16         CONTINUE
              NFS          = NFS + 1
              IF (NFS .GT. NFMAX) GO TO 900
              NFACE(1,NFS) = 0
              NFACE(2,NFS) = NS(2)
              NFACE(3,NFS) = NS(3)
              NFACE(4,NFS) = NS(4)
              IF (NS(4) .EQ. 0) THEN
                  NT = NT + 1
                  NFACE(5,NFS) = NT
              ELSE
                  NQ = NQ + 1
                  NFACE(5,NFS) = NQ
              END IF
   18      CONTINUE
   20    CONTINUE
      ELSE
C
C       CAS RETRIN ON NE S'INTERRESSE QU'AU FACES REFERENCEES
C
        DO 40 IE=1,NE
           CALL CLNOPO(M,M,IANOP2,IANOP4,INOP5,NCGE,NDSDE,NNO,NONO,
     +                 NPO,NOPOI,COOR,NREF)
           IF (NCGE .LT. 5) GO TO 40
           NBFE = NBFACE(NCGE)
           IDEC = NBSOME(NCGE) + NBARET(NCGE)
           DO 48 I=1,NBFE
              NBSF   = NBSFE(I,NCGE-4)
              IF (NREF(IDEC+I) .EQ.0) GOTO 48
C             FACE REFERENCEES
              NFS = NFS + 1
              NFACE(4,NFS) = 0
              NFACE(5,NFS) = NREF(IDEC+I)
              DO 49 IS = 1 , NBSF
   49            NFACE(IS,NFS) = NOPOI(NLF(IS,I,NCGE-4))
   48      CONTINUE
   40    CONTINUE
      ENDIF
      NF    = NFS
      NFF   = NFF + NF
      LFACE = NF * 5
      RETURN
  900 CONTINUE
      WRITE(IMPRIM,1000)
 1000 FORMAT(' ERREUR CFACE3 : TABLEAU DES FACES TROP PETIT !')
      STOP
      END
