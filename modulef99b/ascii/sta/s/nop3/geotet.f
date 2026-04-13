      SUBROUTINE GEOTET(NBL,MU,MUT,MUI,MTI,MTTI,VOL,C,INDIK,JDIK,M,MT,
     +ICUM,JCUM,IK,IB)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP GEOTET
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IMPRESSION DES ELEMENTS TOPOLOGIQUES DU MAILLAGE GENERE
C     IMPRESSION PAR BANDE
C PARAMETRES D ENTREE
C     MU -MU(IK,**) NUMERO DES SOMMETS DES ELEMENTS (NUM.GLOBALE)
C     MUT -MUT(IK* MT) NUMERO DES ELEMENTS ASSOCIES AU NOEUD I
C     MUI -MUI(IK* MT) NUMERO DE SOMMET CORRESPONDANT AU NOEUD I
C     MTI -MTI( M) NOMBRE D ELEMENTS ASSOCIES AU NOEUD I (DANS LA BANDE
C     MTTI -MTTI( M) TABLEAU POINTEUR POUR  MUT ET MUI
C     VOL -VOL( MT) TABLEAU VOLUMES
C     C -C(3,*) TABLEAU DES COORDONNEES (NUM.GLOBALE)
C     INDIK -INDIK(*) NUMERO DE REFERENCE DES NOEUDS
C     JDIK -JDIK(*T) NUMERO DE SOUS DOMAINE DE L ELEMENT
C     M -NOMBRE DE NOEUDS DANS LA BANDE IB
C     MT -NOMBRE D ELEMENTS DANS LA BANDE IB
C     ICUM -INDEX DE CUMUL POR CORRESPONDANCE LOCALE-GLOBALE
C     JCUM -INDEX DE CUMUL POR CORRESPONDANCE LOCALE-GLOBALE
C     IK -NOMBRE DE SOMMETS DE LELEMENT
C     IB -NUMERO DE LA BANDE CONSIDEREE
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C PROGRAMMEUR: MARROCCO.A  IRIA.LABORIA     JAN 1978
C
C ......................................................................
      DIMENSION MU(IK,*),MUT(*),MUI(*),MTI(*),MTTI(*),VOL(*),C(3,*),
     +INDIK(*),JDIK(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C 
      MJ=M
      MTJ=MT
      NEPL=8
      IND=0
      IPAG=1
      WRITE (IMPRIM,1000) IPAG,IB
      WRITE (IMPRIM,1001)
      DO 2 K=1,MJ
      NL=(MTI(K)-1)/NEPL
      NL=NL+1
      IND=IND+NL
      IF(IND.LE.NBL) GOTO 10
      WRITE (IMPRIM,1003)
      IPAG=IPAG+1
      IND=NL
      WRITE (IMPRIM,1000) IPAG,IB
      WRITE (IMPRIM,1001)
   10 CONTINUE
      N1=MTI(K)
      N2=MTTI(K)
      I=K+ICUM
      IF(N1.LE.NEPL) GOTO 20
      WRITE (IMPRIM,1002) I,INDIK(I),C(1,I),C(2,I),C(3,I),N1,
     +(MUT(N2+L),MUI(N2+L),L=1,N1)
      GOTO 2
   20 WRITE (IMPRIM,1004) I,INDIK(I),C(1,I),C(2,I),C(3,I),N1,
     +(MUT(N2+L),MUI(N2+L),L=1,N1)
    2 CONTINUE
      WRITE (IMPRIM,1003)
      IF(IK.NE.4) GOTO 15
      NZI=NBL*2
      IPMAX1=(MTJ+NZI-1)/NZI
      DO 4 IPAG=1,IPMAX1
      WRITE (IMPRIM,1000) IPAG,IB
      WRITE (IMPRIM,2001)
      KBOR1=(IPAG-1)*NZI+1
      KBOR2=IPAG*NZI
      KBOR2=MIN0(KBOR2,MTJ)
      DO 5 JB=KBOR1,KBOR2,2
      J=JB+JCUM
      J1=J+1
      JB1=JB+1
      IF(JB1.LE.MTJ) GOTO 6
      J1=J
      JB1=JB
    6 CONTINUE
      WRITE (IMPRIM,2002) J,JDIK(J),MU(1,J),MU(2,J),MU(3,J),MU(4,J),
     +   VOL(JB),
     +J1,JDIK(J1),MU(1,J1),MU(2,J1),MU(3,J1),MU(4,J1),VOL(JB1)
    5 CONTINUE
    4 WRITE (IMPRIM,2003)
      RETURN
   15 IF(IK.NE.6) GOTO 16
      IPMAX1=(MTJ+NBL-1)/NBL
      DO 7 IPAG=1,IPMAX1
      WRITE (IMPRIM,1000) IPAG,IB
      WRITE (IMPRIM,3001)
      KBOR1=(IPAG-1)*NBL+1
      KBOR2=IPAG*NBL
      KBOR2=MIN0(KBOR2,MTJ)
      DO 8 JB=KBOR1,KBOR2
      J=JB+JCUM
      WRITE (IMPRIM,3002) J,JDIK(J),MU(1,J),MU(2,J),MU(3,J),MU(4,J),
     +   MU(5,J),
     +MU(6,J),VOL(JB)
    8 CONTINUE
    7 WRITE (IMPRIM,3003)
      RETURN
   16 IF(IK.NE.8) RETURN
      IPMAX1=(MTJ+NBL-1)/NBL
      DO 11 IPAG=1,IPMAX1
      WRITE (IMPRIM,1000) IPAG,IB
      WRITE (IMPRIM,4001)
      KBOR1=(IPAG-1)*NBL+1
      KBOR2=IPAG*NBL
      KBOR2=MIN0(KBOR2,MTJ)
      DO 12 JB=KBOR1,KBOR2
      J=JB+JCUM
      WRITE (IMPRIM,4002) J,JDIK(J),MU(1,J),MU(2,J),MU(3,J),MU(4,J),
     +   MU(5,J),
     +MU(6,J),MU(7,J),MU(8,J),VOL(JB)
   12 CONTINUE
   11 WRITE (IMPRIM,4003)
C
C1000 FORMAT('1',20X,'PAGE',I5,10X,'BAND' ,I5)                          #GB
C1001 FORMAT(1X,130('-')/1X,'I',9X,'I',15X,'I',15X,'I',15X,'I',5X,'I',  #GB
C    +64X,'I'/1X,'I',' NODE NO' ,'I',4X,'ABSCISSA',3X,'I',4X,'ORDINATE' #GB
C    +,3X,'I',4X,'HEIGHT',7X,'I',' NEA ' ,'I',6X,'ELEMENTS ASSOCIATED   #GB
C    +AND NUMBER OF CORRESPONDING VERTEX',5X,'I'/1X,130('-'))           #GB
C1002 FORMAT(1X,'I',I5,1X,I2,1X,'I',3(E13.4,2X,'I'),1X,I3,1X,T131,'I',  #GB
C    +T66,'I',8(I5,'.',I1,1X)/(T2,'I',T12,'I',T28,'I',T44,'I',T60,'I',  #GB
C    +T66,'I',T131,'I',T67,8(I5,'.',I1,1X)))                            #GB
C1003 FORMAT(1X,130('-'))                                               #GB
C1004 FORMAT(1X,'I',I5,1X,I2,1X,'I',3(E13.4,2X,'I'),1X,I3,1X,T131,'I',  #GB
C    +T66,'I',8(I5,'.',I1,1X))                                          #GB
C2001 FORMAT(1X,2(60('-'),5X)/1X,2('I',13X,'I',4X,' VERTEX NUMBERS      #GB
C    +'   ,3X,'I',15X,'I',5X)/1X,2('I',13X,'I',28X,'I',15X,'I',5X)/     #GB
C    +1X,2('I',' TETRAHEDRA DS' ,'I',4X,'S1',5X,'S2',5X,'S3',5X,'S4',   #GB
C    +1X,'I',2X,'VOLUME',7X,'I',5X)/1X,2(60('-'),5X))                   #GB
C2002 FORMAT(1X,2('I',1X,I6,3X,I2,1X,'I',4(1X,I5,1X),'I',E13.4,2X,'I',  #GB
C    +5X))                                                              #GB
C2003 FORMAT(1X,2(60('-'),5X))                                          #GB
C3001 FORMAT(1X,74('-')/1X,'I',13X,'I',4X,' VERTEX NUMBERS  ' ,17X,'    #GB
C    +I',15X,'I'/1X,'I',13X,'I',42X,'I',15X,'I'/1X,'I',                 #GB
C    +' PENTAHEDRA DS','                                                #GB
C    +I',4X,'S1',5X,'S2',5X,'S3',5X,'S4',5X,'S5',                       #GB
C    +5X,'S6',             1X                                           #GB
C    +,'I',2X,'VOLUME',7X,'I',/1X,74('-'))                              #GB
C3002 FORMAT(1X,'I',1X,I6,3X,I2,1X,'I',6(1X,I5,1X),'I',E13.4,2X,'I')    #GB
C3003 FORMAT(1X,74('-'))                                                #GB
C4001 FORMAT(1X,88('-')/1X,'I',13X,'I',4X,' VERTEX NUMBERS  ' ,31X,'    #GB
C    +I',15X,'I'/1X,'I',13X,'I',56X,'I',15X,'I'/1X,'I',                 #GB
C    +' HEXAHEDRA  DS','                                                #GB
C    +I',4X,'S1',5X,'S2',5X,'S3',5X,'S4',5X,'S5',5X,                    #GB
C    +'S6',5X,'S7',5X,'S8'                                              #GB
C    +,                                                              1X #GB
C    +,'I',2X,'VOLUME +-' ,4X,'I'/1X,88('-'))                           #GB
C4002 FORMAT(1X,'I',1X,I6,3X,I2,1X,'I',8(1X,I5,1X),'I',E13.4,2X,'I')    #GB
C4003 FORMAT(1X,88('-'))                                                #GB
C                                                                       
 1000 FORMAT('1',20X,'PAGE',I5,10X,'BANDE' ,I5)                         #F
 1001 FORMAT(1X,130('-')/1X,'I',9X,'I',15X,'I',15X,'I',15X,'I',5X,'I',  #F
     +64X,'I'/1X,'I',' NOEUD NR' ,'I',4X,'ABSCISSE',3X,'I',4X,'ORDONNEE'#F
     +,3X,'I',4X,'COTE',7X,'I',' NEA ' ,'I',6X,'ELEMENTS   ASSOCIES ET N#F
     +UMERO DE SOMMET CORRESPONDANT',5X,'I'/1X,130('-'))                #F
 1002 FORMAT(1X,'I',I5,1X,I2,1X,'I',3(E13.4,2X,'I'),1X,I3,1X,T131,'I',  #F
     +T66,'I',8(I5,'.',I1,1X)/(T2,'I',T12,'I',T28,'I',T44,'I',T60,'I',  #F
     +T66,'I',T131,'I',T67,8(I5,'.',I1,1X)))                            #F
 1003 FORMAT(1X,130('-'))                                               #F
 1004 FORMAT(1X,'I',I5,1X,I2,1X,'I',3(E13.4,2X,'I'),1X,I3,1X,T131,'I',  #F
     +T66,'I',8(I5,'.',I1,1X))                                          #F
 2001 FORMAT(1X,2(60('-'),5X)/1X,2('I',13X,'I',4X,' NUMERO DES SOMMETS  #F
     +'   ,3X,'I',15X,'I',5X)/1X,2('I',13X,'I',28X,'I',15X,'I',5X)/    1#F
     +X,2('I',' TETRAEDRE SD' ,'I',4X,'S1',5X,'S2',5X,'S3',5X,'S4',1X,'I#F
     +',2X,'VOLUME',7X,'I',5X)/1X,2(60('-'),5X))                        #F
 2002 FORMAT(1X,2('I',1X,I6,3X,I2,1X,'I',4(1X,I5,1X),'I',E13.4,2X,'I',  #F
     +5X))                                                              #F
 2003 FORMAT(1X,2(60('-'),5X))                                          #F
 3001 FORMAT(1X,74('-')/1X,'I',13X,'I',4X,' NUMERO DES SOMMETS  ' ,17X,'#F
     +I',15X,'I'/1X,'I',13X,'I',42X,'I',15X,'I'/1X,'I',' PENTAEDRE SD','#F
     +I',4X,'S1',5X,'S2',5X,'S3',5X,'S4',5X,'S5',5X,'S6',             1X#F
     +,'I',2X,'VOLUME',7X,'I',/1X,74('-'))                              #F
 3002 FORMAT(1X,'I',1X,I6,3X,I2,1X,'I',6(1X,I5,1X),'I',E13.4,2X,'I')    #F
 3003 FORMAT(1X,74('-'))                                                #F
 4001 FORMAT(1X,88('-')/1X,'I',13X,'I',4X,' NUMERO DES SOMMETS  ' ,31X,'#F
     +I',15X,'I'/1X,'I',13X,'I',56X,'I',15X,'I'/1X,'I',' HEXAEDRE  SD','#F
     +I',4X,'S1',5X,'S2',5X,'S3',5X,'S4',5X,'S5',5X,'S6',5X,'S7',5X,'S8'#F
     +,                                                               1X#F
     +,'I',2X,'VOLUME +-' ,4X,'I'/1X,88('-'))                           #F
 4002 FORMAT(1X,'I',1X,I6,3X,I2,1X,'I',8(1X,I5,1X),'I',E13.4,2X,'I')    #F
 4003 FORMAT(1X,88('-'))                                                #F
C  
      END
