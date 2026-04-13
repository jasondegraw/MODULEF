      SUBROUTINE IMTAIL(M,IAMAIL,MAI2,MAII,MAIJ,IMPR1,
     +                   IIMPR,JIMPR,I)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DU TABLEAU MAIL DE LA SD MAIL
C  ---
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*)
      INTEGER MAI2(*),MAII(*),MAIJ(*)
C
      IMPRIM = IINFO('I')
C
      NCACAR = MAI2(7)
      NCOPNP = MAI2(8)
      NOPFI  = MAI2(12)
C     --- IMPRESSION DES ELEMENTS DU MAILLAGE SI NOPFI= 0   ---
      IF ( NOPFI .EQ. 1 ) GO TO 19
         IA  = IAMAIL
         NNO    = M(IA+6)
         IF ( NCACAR .NE. 0 ) NNO = M(IA+7)
         NTALIR = M(IA+5)
         NMAE   = M(IA+3)
         ICTEL  = M(IA+2)
         IF ( NCACAR ) 9,9,10
    9    IIMPR = IIMPR + 1
         IF ( IIMPR .EQ. 1 ) THEN
         WRITE (IMPRIM,700) (M(IA+J),J=1,5),NNO,(M(IA+6+J),J=1,NNO)
         ELSE
         IF ( IIMPR .EQ. 10 ) IIMPR = 0
         WRITE (IMPRIM,710) (M(IA+J),J=1,5),NNO,(M(IA+6+J),J=1,NNO)
         END IF
         IA     = IA+6+NNO
         GO TO 11
   10    JIMPR = JIMPR + 1
         IF ( JIMPR .EQ. 1 ) THEN
         WRITE (IMPRIM,800) (M(IA+J),J=1,6),NNO,(M(IA+7+J),J=1,NNO)
         ELSE
         IF ( JIMPR .EQ. 10 ) JIMPR = 0
         WRITE (IMPRIM,810) (M(IA+J),J=1,6),NNO,(M(IA+7+J),J=1,NNO)
         END IF
         IA     = IA+7+NNO
   11    IF ( NCOPNP-1 ) 12,13,13
   12    NPO    = M(IA+1)
         WRITE (IMPRIM,900) NPO,(M(IA+J+1),J=1,NPO)
         IA     = IA+1+NPO
   13    NTALIR = NTALIR-1
         IF ( NTALIR ) 17,17,14
   14    IMM    = MAII(ICTEL) + 1
         DO 16 J=1,NTALIR
            NTTE = MAIJ(IMM)
            NITE = MAIJ(IMM+1)
            LL   = 1
            DO 15 JJ=1,NITE
               LL = LL*MAIJ(IMM+1+JJ)
   15       CONTINUE
            CALL IMPTAB(M,M,M,M,NTTE,IA+1,LL,CHAR4(JN))
            IA   = IA+LL
            IMM  = IMM+2+NITE
   16    CONTINUE
   17    CONTINUE
         IF ( NMAE .EQ. 0 ) GO TO 18
         IA= IA+1
         INING = M(IA)
         IF ( INING .EQ. 1 ) WRITE (IMPRIM,1001) (M(IA+J-1),J=2,NMAE)
         IF ( INING .EQ. 2 ) WRITE (IMPRIM,1002) (M(IA+J-1),J=2,NMAE)
         IF ( INING .EQ. 3 ) WRITE (IMPRIM,1003) (M(IA+J-1),J=2,NMAE)
         IA= IA+NMAE-1
   18    CONTINUE
   19 CONTINUE
      IAMAIL = IA
C
C 700 FORMAT(67('-')/,'| ELEMENT ','| TYPE ','| NBER OF WORDS','| S-D ',#GB
C    +  '| TABLES   ','| NBER OF NODES  | ',/,67('-')/                  #GB
C    +  '|',I6,3X,'|',I3,3X,'|',I6,8X,'|',I4,1X,'|',I6,4X,'|',I6,10X,'|'#GB
C    + /,' NODE NUMBERS   :',9I6/(26X,9I6))                             #GB
C 710 FORMAT(67('-')/                                                   #GB
C    +  '|',I6,3X,'|',I3,3X,'|',I6,8X,'|',I4,1X,'|',I6,4X,'|',I6,10X,'|'#GB
C    + /,' NODE NUMBERS   :',9I6/(26X,9I6))                             #GB
C 800 FORMAT(75('-')/,'| ELEMENT ','| TYPE ','| NBER OF WORDS','| S-D ',#GB
C    +  '| TABLES   ','| NCCAR ','| NBER OF NODES  | ',/,75('-')/       #GB
C    +  '|',I6,3X,'|',I3,3X,'|',I6,8X,'|',I4,1X,'|',I6,4X,'|',I6,1X,'|',#GB
C    +  I6,10X,'|'/,' NODE NUMBERS   :        ',8I6/(30X,8I6))          #GB
C 810 FORMAT(75('-')/                                                   #GB
C    +  '|',I6,3X,'|',I3,3X,'|',I6,8X,'|',I4,1X,'|',I6,4X,'|',I6,1X,'|',#GB
C    +  I6,10X,'|'/,' NODE NUMBERS   :        ',8I6/(30X,8I6))          #GB
C 900 FORMAT(' NUMBER OF POINTS',I4,' : ',8I6/(25X,8I6))                #GB
C1001 FORMAT(' REFERENCE (FACES EDGES VERTICES) : ',6I6/(12X,10I6))     #GB
C1002 FORMAT(' REFERENCE (EDGES VERTICES) : ',6I6/(12X,10I6))           #GB
C1003 FORMAT(' REFERENCE (VERTICES) : ',6I6/(12X,10I6))                 #GB
C
  700 FORMAT(67('-')/,'| ELEMENT ','| TYPE ','| NBRE DE MOTS ','| S-D ',#F
     +  '| TABLEAUX ','| NBRE DE NOEUDS | ',/,67('-')/                  #F
     +  '|',I6,3X,'|',I3,3X,'|',I6,8X,'|',I4,1X,'|',I6,4X,'|',I6,10X,'|'#F
     + /,' NUMERO DES NOEUDS :',9I6/(26X,9I6))                          #F
  710 FORMAT(67('-')/                                                   #F
     +  '|',I6,3X,'|',I3,3X,'|',I6,8X,'|',I4,1X,'|',I6,4X,'|',I6,10X,'|'#F
     + /,' NUMERO DES NOEUDS :',9I6/(26X,9I6))                          #F
  800 FORMAT(75('-')/,'| ELEMENT ','| TYPE ','| NBRE DE MOTS ','| S-D ',#F
     +  '| TABLEAUX ','| NCCAR ','| NBRE DE NOEUDS | ',/,75('-')/       #F
     +  '|',I6,3X,'|',I3,3X,'|',I6,8X,'|',I4,1X,'|',I6,4X,'|',I6,1X,'|',#F
     +  I6,10X,'|'/,' NUMERO DES NOEUDS :        ',8I6/(30X,8I6))       #F
  810 FORMAT(75('-')/                                                   #F
     +  '|',I6,3X,'|',I3,3X,'|',I6,8X,'|',I4,1X,'|',I6,4X,'|',I6,1X,'|',#F
     +  I6,10X,'|'/,' NUMERO DES NOEUDS :        ',8I6/(30X,8I6))       #F
  900 FORMAT(' NOMBRE DE POINTS',I4,' : ',8I6/(25X,8I6))                #F
 1001 FORMAT(' REFERENCE (FACES ARETES SOMMETS) : ',6I6/(12X,10I6))     #F
 1002 FORMAT(' REFERENCE (ARETES SOMMETS) : ',6I6/(12X,10I6))           #F
 1003 FORMAT(' REFERENCE (SOMMETS) : ',6I6/(12X,10I6))                  #F
C
      END
