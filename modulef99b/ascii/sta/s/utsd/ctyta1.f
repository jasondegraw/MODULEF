      SUBROUTINE CTYTA1(NE,NTACE,NTAE4,NONOEU,
     +                  NTYE,NFTAE,NTAE6,NTAE7,RE,DE,
     +                  NTYS,NFTAES,NTAS6,NTAS7,RS,DS,ICNTR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        S.P. CTYTA1 APPELE PAR CTYTAE
C                       -------------------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRANSFORMER UNE S.D. TAE REELLE SIMPLE EN DOUBLE PRECISION
C ----- OU LE CONTRAIRE
C
C PARAMETRES D ENTREE :
C --------------------
C NE    : NBRE D ELEMENTS DU MAILLAGE
C NTACE : NBRE DE TABLEAUX ASSOCIES A CHAQUE ELEMENT DU MAILLAGE
C NTAE4 : TABLEAU DES CARACTERISTIQUES DES NTACE TABLEAUX ELEMENTAIRES
C NONOEU: NO DES NOEUDS DE L ELEMENT COURANT
C NTYE  : TYPE DES TABLEAUX DE LA S.D.E. TAE
C NFTAE : NO FICHIER DE LA S.D.E TAE
C NTAE6 : TABLEAU TAE6 PRECEDE DE 2 ENTIERS
C NTAE7 : TABLEAU TAE6 PRECEDE DE 1 ENTIER
C RE    : TABLEAU TAE6 DECALE DE 2 MOTS . REEL SIMPLE PRECISION
C DE    : TABLEAU TAE6 DECALE DE 2 MOTS . REEL DOUBLE PRECISION
C NTYS  : TYPE DES TABLEAUX DE LA S.D.S. TAE
C NFTAES: NO FICHIER DE LA S.D.S TAE
C RS    : TABLEAU TAE6 DE LA S.D.S TAE REEL DOUBLE PRECISION
C DS    : TABLEAU TAE6 DE LA S.D.S TAE REEL DOUBLE PRECISION
C
C PROGRAMMEUR: A.PERRONNET LAN189 ET IRIA DECEMBRE 1978
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DOUBLE PRECISION DE,DS
      DIMENSION NTAE4(*),NONOEU(*),RE(*),DE(*),RS(*),DS(*),NTAE6(*),
     +          NTAE7(*),NTAS6(*),NTAS7(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    6 FORMAT('0',130('%')/' ERREUR CTYTA1:NBRE DES INDICES DU',I5,
     +'-EME TABLEAU ELEMENTAIRE=',I5,' AU LIEU DE 1 OU 2'/1X,130('%'))
C
      IF(NTYE.NE.2) GOTO 100
C
C     NTYE=2 , NTYS=5 OU 6
C     --------------------
C
            DO 1 N=1,NE
            READ (NFTAE) LE,NTYPE,NOEUD,(NONOEU(I),I=1,NOEUD)
            WRITE(NFTAES)LE,NTYPE,NOEUD,(NONOEU(I),I=1,NOEUD)
                 DO 2 I=1,NTACE
                 NINDI=NTAE4(4*I-1)
                 IF(NINDI-1) 3,4,5
    3            WRITE (IMPRIM,6) NINDI
                 STOP
    5            IF(NINDI-2) 7,7,3
C
C     2 INDICES
C
    7            READ (NFTAE) LE,L1,L2,((RE(J+(K-1)*L1),J=1,L1),K=1,L2)
                 J1 = 0
                 J2 = 0
                 L=L1*L2
                 GOTO 8
C
C     1 INDICE
C
    4            READ (NFTAE) LE,L1,(RE(J),J=1,L1)
                 L=L1
                 J1 = 0
                 J2 = 0
                 IF(I.NE.ICNTR) GO TO 8
                 IASIT3 = NTAE7(4)
C                NOMBRE DE VALEURS QUI CHANGENT DE TYPE
C
                 L    = LE-1-IASIT3
                 J1   = IASIT3/2
                 J2   = IASIT3
                 L1   = J1 + L
                 CALL TRTATA(RE,DS,IASIT3)
                 NTAS7(8) = 5
    8                 DO 9 J=1,L
                      DS(J1+J)=DBLE(RE(J2+J))
    9                 CONTINUE
                 IF(NINDI-1) 10,10,11
   10            LE=L1*2+1
                 WRITE(NFTAES) LE,L1,(NTAS7(J),J=2,LE)
                 GOTO 2
   11            LE=LE*2-2
                 WRITE(NFTAES) LE,L1,L2,(NTAS6(J),J=3,LE)
    2            CONTINUE
    1       CONTINUE
      GOTO 1000
C
C     NTYE=5,6  NTYS=2
C     ----------------
C
  100       DO 21 N=1,NE
            READ (NFTAE) LE,NTYPE,NOEUD,(NONOEU(I),I=1,NOEUD)
            WRITE(NFTAES)LE,NTYPE,NOEUD,(NONOEU(I),I=1,NOEUD)
                 DO 22 I=1,NTACE
                 NINDI=NTAE4(4*I-1)
                 IF(NINDI-1) 23,24,25
   23            WRITE (IMPRIM,6) NINDI
                 STOP
   25            IF(NINDI-2) 27,27,23
C
C     2 INDICES
C
   27            READ (NFTAE) LE,(NTAE6(J),J=1,LE)
                 L1=NTAE6(1)
                 L2=NTAE6(2)
                 L=L1*L2
                 J1 = 0
                 J2 = 0
                 GOTO 28
C
C     1 INDICE
C
   24            READ (NFTAE) LE,(NTAE7(J),J=1,LE)
                 L1=NTAE7(1)
                 L=L1
                 J1 = 0
                 J2 = 0
                 IF(I.NE.ICNTR) GO TO 28
                 IASIT3 = NTAE7(4)
                 L      = (LE - 1 -IASIT3)/2
                 J1     = IASIT3
                 J2     = IASIT3/2
                 L1     = J1 + L
                 CALL TRTATA(DE,RS,IASIT3)
                 NTAS7(8) = 2
   28                 DO 29 J=1,L
                      RS(J1+J)=DE(J2+J)
   29                 CONTINUE
                 LE=L+J1+NINDI
                 IF(NINDI-1) 30,30,31
   30            WRITE(NFTAES) LE,L1,(NTAS7(J),J=2,LE)
                 GOTO 22
   31            WRITE(NFTAES) LE,L1,L2,(NTAS6(J),J=3,LE)
   22            CONTINUE
   21       CONTINUE
C
 1000 RETURN
      END
