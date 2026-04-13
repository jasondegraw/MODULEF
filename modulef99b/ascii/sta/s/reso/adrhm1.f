      SUBROUTINE ADRHM1(NHYP,LPAGE,NBPAG,ADRA,ADRB,ADRC,NCODST,NBPAGE,
     +NA,NB)
C **********************************************************************
C                            ADRHM1
C **********************************************************************
C BUT  : FORMER ADRC MATRICE DES ADRESSES MAXIMALE DE ADRA ET ADRB
C   A PEUT ETRE DIAGONALE, B NE PEUT LETRE
C PARAMETRES D ENTREE
C ------------------
C NHYP   : DIMENSION DE LA MATRICE DES ADRESSES
C NBPAG  : NBRE DE PAGES AVT LA MATRICE DES ADRESSES
C NCODST : NO DE CODE DE STOCKAGE DE A
C          (NCODST=-2  => NCODSA=-1 ET NCODSB=+1)
C PARAMETRES DE RETOUR:
C ---------------------
C NA     :=1 =>  A CONTIENT B
C NB     :=1 =>  B CONTIENT A
C       NBPAGE=NBRE DE PAGES NON NULLES DE HYMC
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C **********************************************************************
      INTEGER ADRA,ADRB,ADRC
      DIMENSION ADRA(*),ADRB(*),ADRC(*)
      NA=0
      NB=0
      L=1+NBPAG*LPAGE
      ADRC(1)=L
      JJJ=0
      IF(NCODST) 1,16,2
C
C A DIAGONALE
   16 NN=NHYP*(NHYP+1)/2
      DO 17 I=2,NN
       LB=ADRB(I)
        IF(LB) 28,28,29
   28   ADRC(I)=0
        GOTO 17
   29   L=L+LPAGE
        ADRC(I)=L
   17 CONTINUE
      NBPAGT=ADRC(NN)/LPAGE+1
      NBPAGE=NBPAGT-NBPAG
      RETURN
C
C CAS SYMETRIQUE
    2 DO 3 J=2,NHYP
      JJ=J-1
        JJJ=JJJ+JJ
        DO 4  I=1,JJ
         IJ=I+JJJ
           LA=ADRA(IJ)
           LB=ADRB(IJ)
           IF(LA .LT. LB) NB=1
           IF(LB .LT. LA) NA=1
             LL=MAX0(LA,LB)
           IF(LL)5,5,6
    5     ADRC(IJ)=0
             GOTO  4
    6     L=L + LPAGE
          ADRC(IJ)=L
    4 CONTINUE
       L=L+LPAGE
      ADRC(JJJ+J)=L
    3 CONTINUE
       NBPAGT=ADRC(NHYP*(NHYP+1)/2)/LPAGE + 1
       NBPAGE=NBPAGT-NBPAG
      GOTO 15
C
C CAS NON SYMETRIQUE
C CAS NCODST=-1 (NCODSA=NCODSB=-1)
C
    1 IF(NCODST .EQ. -2) GOTO 20
      DO 7 I=2,NHYP
       II=I-1
         IJ=I
          DO 8 J=1,II
           LA=ADRA(IJ)
           LB=ADRB(IJ)
           IF(LA .LT. LB) NB=1
           IF(LB .LT. LA) NA=1
             LL=MAX0(LA,LB)
               IF(LL) 9,9,10
    9           ADRC(IJ)=0
                GOTO 8
   10    L=L + LPAGE
         ADRC(IJ)=L
    8   IJ=IJ+NHYP
         IJJ=(I-1)*NHYP
         DO 11 J=1,II
           IJ=IJJ+J
           LA=ADRA(IJ)
           LB=ADRB(IJ)
           IF(LA .LT. LB) NB=1
           IF(LB .LT. LA) NA=1
             LL=MAX0(LA,LB)
             IF(LL) 12,12,13
   12         ADRC(IJ)=0
              GOTO 11
   13      L=L+LPAGE
           ADRC(IJ)=L
   11     CONTINUE
       L=L+LPAGE
       ADRC(IJJ+I)=L
    7 CONTINUE
      NBPAGT=ADRC(NHYP*NHYP)/LPAGE + 1
      NBPAGE=NBPAGT-NBPAG
      GOTO 15
C
C CAS NCODST=-2 (NCODSA=-1   NCODSB=+1)
   20 DO 21 I=2,NHYP
       II=I-1
        IJ=I
         DO 22 J=1,II
          LA=ADRA(IJ)
          IF(LA) 26,26,27
   26     ADRC(IJ)=0
          GOTO 22
   27     L=L+LPAGE
          ADRC(IJ)=L
   22       IJ=IJ+NHYP
       IJJ=(I-1)*NHYP
       JJJ=JJJ+II
        DO 23 J=1,II
         IJ=IJJ+J
         IJ1=JJJ + J
           LA=ADRA(IJ)
           LB=ADRB(IJ1)
            IF(LA .LT. LB) NB=1
            IF(LB .LT. LA) NA=1
           LL=MAX0(LA,LB)
          IF(LL) 24,24,25
   24   ADRC(IJ)=0
        GOTO 23
   25   L=L+LPAGE
        ADRC(IJ)=L
   23 CONTINUE
      L=L+LPAGE
      ADRC(IJJ+I)=L
   21 CONTINUE
      NBPAGT=ADRC(NHYP*NHYP)/LPAGE + 1
      NBPAGE=NBPAGT - NBPAG
   15 RETURN
      END
