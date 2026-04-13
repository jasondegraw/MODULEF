      subroutine soft_copy(devi,str)
      integer devi
      character*(*) str
      include 'td2d.ins'
      external prpmn,longg
      integer prpmn,longg
      external zfndtc
      integer zfndtc
c==========================================================
      real ecra(4)
      integer devv,paroo(10),parii(10)
      character*80 string1
      integer i,k,l,ptf,sfmark,sinfil
      character*64 nommn(8)
      integer lnommn(8),nmn
      logical savinsft,all
      real r1(maxfen),v1(maxfen),b1(maxfen)
      real r2(maxfen),v2(maxfen),b2(maxfen)
       
      do i=1,level        ! sauve colfac et coltrt
        ptf=stkfen(i)
        if(etafen(ptf).eq.allume)then
          r1(ptf)=r(colfac(ptf))
          v1(ptf)=v(colfac(ptf))
          b1(ptf)=b(colfac(ptf))
          r2(ptf)=r(coltrt(ptf))
          v2(ptf)=v(coltrt(ptf))
          b2(ptf)=b(coltrt(ptf))
        endif
      enddo
      sfmark=fmark 
      nmn=8
      call inqstk('fmenus',nommn,lnommn,nmn) ! sauve les menus de la fenetre 'fmenus' 
      call popfn('fgestion',0)
      call popfn('fgeneral',0)
      call popfn('fmenus',0)
      call popfn('fecran',0)
      call popfn('fpads',0)
      call enddev(-abs(devic))        ! fermeture temporaire du device courant
                
c      print*,'ouverture du device de copy'
      all=.false.
      l=min(len(str),len(string1))
      if(devi.eq.0)then
        devv=0
        string1=' '
        call defdev(devv,paroo,parii,string1)
        str=string1
      else
        devv= 2  ! numero du device postscript en general
        string1=str  ! parametres d'appel du postscript:  bw v x10 y12 nlogo ....
        if(index(string1,'++').ne.0)then ! soft_copy special avex les menus
          k=index(string1,'++')
          string1(k:k+1)='  '
          all=.true.
          print*,'SOFT_COPY SPECIAL AVEC LES BOUTONS!!!!'
        endif
        paroo(1)=longg(string1)
        if(paroo(1).le.0)then
          string1=' '
          paroo(1)=1
        endif
        call device(devv,paroo,string1)
      endif
      savinsft=in_soft
      in_soft=.not. all
      call inqcur(existc)  ! y a at'il un curseur? 
      call inbcol(nbcolo)
      call inqtbc(r,v,b,0,nbcolo-1)
      call settbc(r,v,b,0,1,i)
      tmodif = i.eq.0     ! i=0 --> table de couleur modifiable
      if(existc)then  ! si il y a un curseur
        call inqcrc(nbbout,tbout)    ! nombre de touches de la souris
      else
        nbbout=0 
      endif
      if(all)then
        call szscrn(tecran(1),tecran(2),tecran(3),tecran(4))
      else
        call szscrn(ecra(1),ecra(2),ecra(3),ecra(4))
      endif
      call ini_coul  ! initialisation de la table de couleur   
      call updcol    ! mise a jour de la couleur des boutons
      call commen('<<<<<<<<< DEBUT INITIALISATION SOFT_COPY >>>>>>>>>')
      if(.not.all)then
        call fenmn('fecran',ecra)
        i= prpmn('td2d_ecran','fecran')
c       mise a l'echelle des fenetres d'affichages
        call pushmn('td2d_ecran')  
        call inqxbt(ptecran,ecran)    ! taille du bouton ecran utilisable en c.m. 
      endif
      do i=1,level
        ptf=stkfen(i)
        if(etafen(ptf).eq.allume)then
          f(1,ptf)=ecran(1)+rf(1,ptf)*(ecran(2)-ecran(1))
          f(2,ptf)=ecran(1)+rf(2,ptf)*(ecran(2)-ecran(1))
          f(3,ptf)=ecran(3)+rf(3,ptf)*(ecran(4)-ecran(3))
          f(4,ptf)=ecran(3)+rf(4,ptf)*(ecran(4)-ecran(3))
          colfac(ptf)=zfndtc(r1(ptf),v1(ptf),b1(ptf),r,v,b,nbcolo)
          coltrt(ptf)=zfndtc(r2(ptf),v2(ptf),b2(ptf),r,v,b,nbcolo)
          if(coltrt(ptf).eq.0)coltrt(ptf)=coltrt(ptf)+1  ! different de la couleur du fond
          call initbas(ptf,1)
        endif
      enddo
      if(all)then
        call modif_ecran
        do i=2,nmn  ! on refait la pile pour la fenetre 'fmenus' sauf le menu 'menus'  
c          print*,'SOFT_COPY:push "',nommn(i)(1:lnommn(i)),'"'
          call pushmn(nommn(i)(1:lnommn(i)))   ! car il est deja empile par modif_ecran
          sinfil=infile
          infile=non
          call ini_menus
          infile=sinfil
        enddo
      endif
      ptout=0
      ptin=0
      if(.not.all)then
        call popfn('fecran',0)
      endif
      sfmark=fmark
c     affiche toute les fenetres
      call cleare(ptecran)  ! met l'ecran dans sa couleur de fond 
      call commen('<<<<<<<<<< FIN INITIALISATION SOFT_COPY >>>>>>>>>>')
      do i=1,level
        ptf=stkfen(i)
        if(etafen(ptf).eq.allume)then
          call qcoiso(ptf)
          call drwfen(ptf)
          call afffen(ptf)
        endif
      enddo
      call dsplay(0)

      in_soft=savinsft
      call enddev(abs(devv))  ! fermeture du device de sortie
                                                        
      print*,'SOFT_COPY: on reinitialise',devic
cxxxx      call defdev(-abs(devic),paro,pari,strdev)
      call device(abs(devic),paro,strdev)
      call inqcur(existc)  ! y a at'il un curseur? 
      if(existc)then   ! si il y a un curseur
        call devici(abs(devic),pari)
      endif
      call inbcol(nbcolo)
      call inqtbc(r,v,b,0,nbcolo-1)
      call settbc(r,v,b,0,1,i)
      tmodif = i.eq.0     ! i=0 --> table de couleur modifiable
      if(existc)then  ! si il y a un curseur
        call inqcrc(nbbout,tbout)    ! nombre de touches de la souris
      else
        nbbout=0 
      endif
      call szscrn(tecran(1),tecran(2),tecran(3),tecran(4))
      call ini_coul ! initialisation de la table de couleur   
      call updcol   ! mise a jour de la couleur des boutons
      do i=1,level       ! restaure colfac et coltrt
        ptf=stkfen(i)
        if(etafen(ptf).eq.allume)then
          f(1,ptf)=ecran(1)+rf(1,ptf)*(ecran(2)-ecran(1))
          f(2,ptf)=ecran(1)+rf(2,ptf)*(ecran(2)-ecran(1))
          f(3,ptf)=ecran(3)+rf(3,ptf)*(ecran(4)-ecran(3))
          f(4,ptf)=ecran(3)+rf(4,ptf)*(ecran(4)-ecran(3))
          colfac(ptf)=zfndtc(r1(ptf),v1(ptf),b1(ptf),r,v,b,nbcolo)
          coltrt(ptf)=zfndtc(r2(ptf),v2(ptf),b2(ptf),r,v,b,nbcolo)
          call initbas(ptf,1)
        endif
      enddo
      call modif_ecran
c      print*,'soft_copy: nmn=',nmn
      do i=2,nmn  ! on refait la pile pour la fenetre 'fmenus' sauf le menu 'menus'  
c        print*,'push "',nommn(i)(1:lnommn(i)),'"'
        call pushmn(nommn(i)(1:lnommn(i)))   ! car il est deja empile par modif_ecran
        call ini_menus
      enddo

c      call ini_menus
c      call prp_menus
c     affiche toute les fenetres
      call cleare(ptecran)  ! met l'ecran dans sa couleur de fond 
      fmark=sfmark
      do i=1,level
        ptf=stkfen(i)
        if(etafen(ptf).eq.allume)then
          call qcoiso(ptf)
          if(infile.eq.non)then  ! interactif
c           re-affichage de la fenetre 
            call drwfen(ptf)
            call afffen(ptf)
          endif
        endif
      enddo
cx      call dsplay(0)
      end
