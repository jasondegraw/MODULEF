         SUBROUTINE IMMAI3(MAI3)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DU TABLEAU MAI3  DE LA SD MAIL
C  ---
C  ...................................................................
      CHARACTER*4 CHAR4
      INTEGER MAI3(*)
C
C  ----    ADRESSER LA SD MAIL    ----
C
      IMPRIM = IINFO('I')
C      ILANG  = IINFO('LANGUE')     OPTIM
C
      WRITE (IMPRIM,1300)
      WRITE (IMPRIM,200) (MAI3(I),I=1,4)
      NDSS = MAI3(4)
      IF ( NDSS .EQ. 0 ) NDSS= 1
      IMA  = 4
      WRITE (IMPRIM,300) (J,(MAI3(IMA+(J-1)*32+2*I-1),
     +                       MAI3(IMA+(J-1)*32+2*I),I=1,8),J=1,NDSS)
      WRITE (IMPRIM,400)
      WRITE (IMPRIM,500) (J,(MAI3(IMA+(J-1)*32+2*I-1),
     +                       MAI3(IMA+(J-1)*32+2*I),I=9,16),J=1,NDSS)
      WRITE (IMPRIM,400)
C
C 200 FORMAT(' NUMBER OF ELEMENTS                          (NE) : ',I6/ #GB
C    +       ' NUMBER OF NODES                            (NOE) : ',I6/ #GB
C    +       ' NUMBER OF POINTS                            (NP) : ',I6/ #GB
C    +       ' NUMBER OF SUB-DOMAINS                     (NDSD) : ',I6) #GB
C 300 FORMAT(//21X,'*** TABLE OF THE TYPES OF ELEMENTS ***'//           #GB
C    +    ,80('-')/,'|  S-D |',6X,'NODE ',6X,'|',4X,                    #GB
C    +    'SEGMENT',6X,'|',5X,'TRIANGLE',4X,'|',4X,'QUADRANGLE   |',5X  #GB
C    +    /,80('-')/,'|',6X,4('| STRAIGHT CURVED '),'|'                 #GB
C    +    /,80('-')/                                                    #GB
C    +    ('|',I3,3X,'|',4(2A4,'|',2A4,'|')))                           #GB
C 400 FORMAT(80('-')///)                                                #GB
C 500 FORMAT(80('-')/,'|  S-D |',3X,'TETRAHEDRON',3X,'|',3X,            #GB
C    +    'PENTAHEDRON',3X,'|',3X,'HEXAHEDRON',3X,' |   SUPER-ELEMENT | #GB
C    +    ',/,80('-')/,'|',6X,4('| STRAIGHT CURVED '),'|'               #GB
C    +    /,80('-')/('|',I3,3X,'|',4(2A4,'|',2A4,'|')))                 #GB
C1300 FORMAT(/' TABLE  M A I 3 '/1X,14('-')/)                           #GB
C
  200 FORMAT(' NOMBRE D''ELEMENTS                           (NE) : ',I6/#F
     +       ' NOMBRE DE NOEUDS                           (NOE) : ',I6/ #F
     +       ' NOMBRE DE POINTS                            (NP) : ',I6/ #F
     +       ' NOMBRE DE SOUS-DOMAINES                   (NDSD) : ',I6) #F
  300 FORMAT(//21X,'*** TABLEAU DES TYPES D''ELEMENTS ***'//            #F
     +    ,80('-')/,'|  S-D |',6X,'NOEUD',6X,'|',4X,                    #F
     +    'SEGMENT',6X,'|',5X,'TRIANGLE',4X,'|',4X,'QUADRANGLE   |',5X  #F
     +    /,80('-')/,'|',6X,4('|  DROIT   COURBE '),'|'                 #F
     +    /,80('-')/                                                    #F
     +    ('|',I3,3X,'|',4(2A4,'|',2A4,'|')))                           #F
  400 FORMAT(80('-')///)                                                #F
  500 FORMAT(80('-')/,'|  S-D |',4X,'TETRAEDRE',4X,'|',4X,              #F
     +    'PENTAEDRE',4X,'|',4X,'HEXAEDRE',4X,' |   SUPER-ELEMENT |     #F
     +    ',/,80('-')/,'|',6X,4('|  DROIT   COURBE '),'|'               #F
     +    /,80('-')/('|',I3,3X,'|',4(2A4,'|',2A4,'|')))                 #F
 1300 FORMAT(/' TABLEAU  M A I 3 '/1X,16('-')/)                         #F
C
      END
