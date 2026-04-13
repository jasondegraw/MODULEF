      logical function action(act,ptbut)
      integer act,ptbut
c===================================================================
      include 'td2d.ins'
      include 'lgparam.ins'
      include 'bds.ins'
      external lire_obj
      integer  lire_obj
      external pticod
      integer pticod
      external get_obj,find_obj
      integer get_obj,find_obj
      external lgqnu,lgscan
      real lgqnu
      integer lgscan
      external zfndtc
      integer zfndtc
      external hitcom
      integer hitcom
      external longg
      integer longg
c ======================================================================
      save
      integer typbt,icod,lcod,litm,rflx
      character*132 cod,itm
      logical onof,desbt,afic
      real valgr,xxcp,yycp
      integer status
      character*64 mess
      integer i,j,k,l,fmark2,ptbut1
      integer pto,ptoc,adr1,na,nf,ns,adrc
      real valmi,valma,valdef
      real obsph(3)        ! Angle/ox (quelconque)
                           ! Angle elevation/xoy [ -pi/2 ... pi/2 ]
                           ! Distance/pvu ( >=0 )
      double precision rrval
      integer coltxt,colfnd
      integer i1,i2,i3,opt,ptt,lident,res,add,prec,ptf
      real rr,vv,bb
      real valnu
      real dx,dy,vvv(2),p0(3),msq(4),bbeta
      integer tab(maxref)
      integer echsol
      real cofsol
      character*16 identt
      character*4 typccc(0:1)
      real ccc(0:1)
      logical ctypc
      character*64 nommn(8)
      integer lnommn(8),nmn
      character*2 vert(3)
      data vert/'OX','OY','OZ'/
c      print*,'initialisation des data des actions de ACTION '
c      print*,'    ptbut=',ptbut,' act=',act
      action=.true.
      call inqbut(ptbut,typbt,cod,lcod,icod,itm,litm,valgr
     +             ,onof,desbt,afic,rflx)
c      if(lcod.gt.0)print*,'cod="',cod(1:lcod),'"'
c      if(litm.gt.0)print*,'itm="',itm(1:litm),'"'
       
  if(act == 0)return
  if(act == -1)then
c      print*,'initialisation du code des actions de ACTION'
      call ini_menus 
  return
  endif
 SELECT CASE(ACT)
 CASE( 1)    ! action 1 [call_visu3d]
      call ini_visu3d(1)  ! mise a jour eventuelle des curseurs
      call pushmn('visu3d')
   return
 CASE( 2)    ! action 2 [ecran_ctrl]
      call ecran_ctrl 
   return
 CASE( 3)    ! action 3 [ini_copier_vis3d]
        call instxt(outfil,
     +  'Montrer la fenetre sur la quelle on va copier la description'  #FR
     +  // ' de la visualisation')                                      #FR
c    +  'Show the window on which we shall copy the description'        #GB
c    +  // ' of the visualisation parameters')                          #GB
       call instxt(outfil,'NE LA "MARQUEZ" PAS S.V.P.!!!')              #FR
c      call instxt(outfil,'DO NOT "MARK" IT PLEASE!!!')                 #GB
       call afftxt(outfil)
   return
 CASE( 4)    ! action 4 [copier_vis3d]
        call clique_fen(xxcm,yycm)
        if(lev.eq.0)then
          call instxt(outfil,
     +     'VISU3D: Vous n''avez pas montre une fenetre!')              #FR
c    +     'VISU3D: You have not show a window!')                       #GB
          call afftxt(outfil)
          call dring
          return
        endif
        fmark2=stkfen(lev)   ! fenetre but
        call instxt(outfil,'On copie la description de la visualisation'#FR
     +   //' sur cette fenetre')                                        #FR
c       call instxt(outfil,'We copy the visualisation parameters'       #GB
c    +   //' on that window')                                           #GB
        call afftxt(outfil)
        do i=1,3
          pobs(i,fmark2)=pobs(i,fmark)
          pvu(i,fmark2) =pvu(i,fmark)
        enddo
        alpha(fmark2)=alpha(fmark)
        verti(fmark2)=verti(fmark)
   return
 CASE( 5)    ! action 5 [pvuz]
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      pvu(3,fmark)=valgr
      ptbut1=ptbut
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d pvu'
     +   ,pvu(1,fmark),',',pvu(2,fmark),',',pvu(3,fmark)
      endif
   return
 CASE( 6)    ! action 6 [upd_cur1]
        ptbut=ptbut1
        call getcur(ptbut,valmi,valma,valdef)    ! mise a jour du curseur clique
        call adaptc(ptbut,valmi,valma,valgr)
c       mise a jour des curseurs dependants du curseur clique
        call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
        call valcur(ptlon,obsph(1)*180./pi)
        call valcur(ptlat,obsph(2)*180./pi)
        call getcur(ptdis,valmi,valma,valdef)
        valgr=obsph(3)
        if( valgr.gt.valmi+0.9*(valma-valmi)
     +  .or.valgr.lt.valmi+0.1*(valma-valmi))
     +  then
          valmi=max(0.5*valgr,1.e-5)   ! distance toujours >0
          valma=4.*valmi
          call setcur(ptdis,valmi,valma,valgr)
        else
          call valcur(ptdis,valgr)
        endif
   return
 CASE( 7)    ! action 7 [pvuy]
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      pvu(2,fmark)=valgr
      ptbut1=ptbut
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d pvu'
     +   ,pvu(1,fmark),',',pvu(2,fmark),',',pvu(3,fmark)
      endif
   return
 CASE( 8)    ! action 8 [pvux]
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      pvu(1,fmark)=valgr
      ptbut1=ptbut
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d pvu'
     +   ,pvu(1,fmark),',',pvu(2,fmark),',',pvu(3,fmark)
      endif
   return
 CASE( 9)    ! action 9 [obsz]
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      pobs(3,fmark)=valgr
      ptbut1=ptbut
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d obsxyz'
     +   ,pobs(1,fmark),',',pobs(2,fmark),',',pobs(3,fmark)
      endif
   return
 CASE( 10)    ! action 10 [obsy]
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      pobs(2,fmark)=valgr
      ptbut1=ptbut
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d obsxyz'
     +   ,pobs(1,fmark),',',pobs(2,fmark),',',pobs(3,fmark)
      endif
   return
 CASE( 11)    ! action 11 [obsx]
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      pobs(1,fmark)=valgr
      ptbut1=ptbut
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d obsxyz'
     +   ,pobs(1,fmark),',',pobs(2,fmark),',',pobs(3,fmark)
      endif
   return
 CASE( 12)    ! action 12 [latitude]
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      obsph(2)=valgr*pi/180.
      call sphcar(obsph,pvu(1,fmark),pobs(1,fmark),verti(fmark))   ! spherique ==>cartesienne
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d latitude',valgr
      endif
   return
 CASE( 13)    ! action 13 [upd_cur2]
        call getcur(ptobsx,valmi,valma,valdef)
        valgr=pobs(1,fmark)
        call adaptc(ptobsx,valmi,valma,valgr)
        call getcur(ptobsy,valmi,valma,valdef)
        valgr=pobs(2,fmark)
        call adaptc(ptobsy,valmi,valma,valgr)
        call getcur(ptobsz,valmi,valma,valdef)
        valgr=pobs(3,fmark)
        call adaptc(ptobsz,valmi,valma,valgr)
   return
 CASE( 14)    ! action 14 [longitude]
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      obsph(1)=valgr*pi/180.
      call sphcar(obsph,pvu(1,fmark),pobs(1,fmark),verti(fmark))   ! spherique ==>cartesienne
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d longitude',valgr
      endif
   return
 CASE( 15)    ! action 15 [dobs]
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      obsph(3)=valgr
      call getcur(ptbut,valmi,valma,valdef)
      if( valgr.gt.valmi+0.9*(valma-valmi)
     +  .or.valgr.lt.valmi+0.1*(valma-valmi))then
        valmi=max(0.5*valgr,1.e-5) ! toujours a une distance >0
        valma=4.*valmi
        call setcur(ptbut,valmi,valma,valgr)
      endif
      call sphcar(obsph,pvu(1,fmark),pobs(1,fmark),verti(fmark))   ! spherique ==>cartesienne
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d distance',obsph(3)
      endif
   return
 CASE( 16)    ! action 16 [verticale]
        verti(fmark)=mod(verti(fmark),3)+1     ! verticale suivante
        call setitm(ptbut,'Verticale\\'//vert(verti(fmark)) )
c       mise a jour des curseurs dependants du curseur clique
        call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
        call valcur(ptlon,obsph(1)*180./pi)
        call valcur(ptlat,obsph(2)*180./pi)
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d verticale',verti(fmark)
      endif
   return
 CASE( 17)    ! action 17 [ouverture]
        alpha(fmark)=valgr*pi/180.
        if(alpha(fmark).eq.0.)then
          call nopers(.true.)
          call auto_fmark(2)
          call setvisu3d
          return
        else
          call nopers(.false.)
        endif
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d aperture',valgr
      endif
   return
 CASE( 18)    ! action 18 [auto]
        call auto_fmark(0)
        call setvisu3d
      if(tracet.ne.0)then
        write(tracet,*)'with visu3d auto'
      endif
   return
 CASE( 19)    ! action 19 [call_lecture]
      call ini_lecture ! mise a jour eventuelle des outxt de lecture
      call pushmn('lecture')
      call lister_obj(ptoutbd)
   return
 CASE( 20)    ! action 20 [detruire_objet]
      call det_objj(stktxt(pstktx))
      call lister_obj(ptoutbd)  ! liste des fichiers deja dans la fenetre
      if(tracet.ne.0)then
        i3=longg(stktxt(pstktx))
        write(tracet,*)'destroy ',stktxt(pstktx)(8:11)
     +                      ,' D',stktxt(pstktx)(1:1)
     +                     ,' ''',stktxt(pstktx)(13:i3),''''
      endif
      pstktx=0   ! init pointeur pile des textes
   return
 CASE( 21)    ! action 21 [push_text]
c      print*,'action push_text incremente pstktx',pstktx,ltext
      pstktx=mod(pstktx+1,mxsktx)       ! empile le texte clique
      lstktx(pstktx)=ltext
      if(ltext.gt.0)then
        stktxt(pstktx)(1:ltext)=text(1:ltext)
      endif
   return
 CASE( 22)    ! action 22 [lire_objet]
      i2=pstktx
      i1=mod(pstktx+mxsktx-1,mxsktx) ! precedent
c      print*,'i1=',i1,' i2=',i2,' pstktx=',pstktx
c      if(lstktx(i1).gt.0)print*,'"',stktxt(i1)(1:lstktx(i1)),'"'
c      if(lstktx(i2).gt.0)print*,'"',stktxt(i2)(1:lstktx(i2)),'"'
      if(lstktx(i1).gt.0 .and. lstktx(i2).gt.0)then
        pto=lire_obj(stktxt(i1)(1:lstktx(i1)),stktxt(i2)(1:lstktx(i2)))
        if(tracet.ne.0)then
          if(stktxt(i1)(1:lstktx(i1)).eq.'sd_b')then
            write(tracet,*)'readg  bb ''',stktxt(i2)(1:lstktx(i2)),''''
          else
            if(lstktx(i2).gt.0)then
              write(tracet,*)'readg ',stktxt(i1)(1:lstktx(i1))
     +                         ,' ''',stktxt(i2)(1:lstktx(i2)),''''
            else
              write(tracet,*)'readg ',stktxt(i1)(1:lstktx(i1))
     +                       ,' ''---------------------------'''
            endif
          endif
        endif
      else
        pto=0
        call instxt(outfil,'LIRE_OBJ: MAUVAIS NOM')                     #FR
c       call instxt(outfil,'LIRE_OBJ: BAD NAM')                         #GB
        call afftxt(outfil)
        call dring
        print*,'LIRE_OBJ: MAUVAIS NOM'                                  #FR
c       print*,'LIRE_OBJ: BAD NAM'                                      #GB
      endif
      call lister_obj(ptoutbd)  ! liste des fichiers deja dans la fenetre
      pstktx=0   ! init pointeur pile des textes
   return
 CASE( 23)    ! action 23 [retirer_occurence]
      i1=pstktx
      i2=mod(pstktx+mxsktx-1,mxsktx) ! precedent
      k=0
      call det_occ(fmark,stktxt(i1),stktxt(i2),k)
      call lister_obj(ptoutbd)  ! liste des fichiers deja dans la fenetre
      if(tracet.ne.0)then
        i3=longg(stktxt(i1))
        write(tracet,*)'supress :',k,'   ',stktxt(i1)(14:17)
     +                      ,' D',stktxt(i1)(7:7)
     +                     ,' ''',stktxt(i1)(19:i3),''''
      endif
      pstktx=0
   return
 CASE( 24)    ! action 24 [add_occurence]
      i2=pstktx
      i1=mod(pstktx+mxsktx-1,mxsktx) ! precedent
      k=0
      call add_occ(fmark,stktxt(i1),stktxt(i2),k)
      call lister_obj(ptoutbd)  ! liste des fichiers deja dans la fenetre
      if(tracet.ne.0)then
        i3=longg(stktxt(i1))
        write(tracet,*)'look :',k,'   ',stktxt(i1)(8:11)
     +                     ,' D',stktxt(i1)(1:1)
     +                     ,' ''',stktxt(i1)(13:i3),''''
      endif
      pstktx=0
   return
 CASE( 25)    ! action 25 [call_solution]
      cofsol=1.
      echsol=0
      call ini_solution(cofsol,echsol)
      call pushmn('solution')
   return
 CASE( 26)    ! action 26 [verif_solution]
       call solution(0,cofsol,echsol) 
   return
 CASE( 27)    ! action 27 [qual_solution]
       call solution(2,cofsol,echsol) 
   return
 CASE( 28)    ! action 28 [hloc_solution]
       call solution(1,cofsol,echsol) 
   return
 CASE( 29)    ! action 29 [ref_som_solution]
       call solution(5,cofsol,echsol) 
   return
 CASE( 30)    ! action 30 [ref_elm_solution]
       call solution(6,cofsol,echsol) 
   return
 CASE( 31)    ! action 31 [surf_solution]
       call solution(3,cofsol,echsol) 
   return
 CASE( 32)    ! action 32 [coef_solut]
      cofsol=valgr
      call valcur(pticod(coef_solut),cofsol)   
   return
 CASE( 33)    ! action 33 [ech_solut]
      echsol=nint(valgr)
      call valcur(pticod(ech_solut),float(echsol))   
   return
 CASE( 34)    ! action 34 [tresca_solution]
       call solution(4,cofsol,echsol) 
   return
 CASE( 35)    ! action 35 [call_fonction]
      call ini_fonction
      call pushmn('fonction')
      pstktx=0
   return
 CASE( 36)    ! action 36 [d2_fonc]
        call bonoff(pticod(d3_fonc),.false.)
        call bonoff(pticod(d2_fonc),.true.)
        if(choixf.eq.surface_fonc)then
          call bonoff(pticod(courbe_fonc),.true.)
          call bonoff(pticod(surface_fonc),.false.)
          choixf=courbe_fonc
        endif
        if(typf.eq.cylindrique_fonc)then
          call bonoff(pticod(cartesienne_fonc),.false.)
          call bonoff(pticod(spherique_fonc),.true.)
          call bonoff(pticod(cylindrique_fonc),.false.)
          typf=spherique_fonc
        endif
        dimf=2
   return
 CASE( 37)    ! action 37 [d3_fonc]
        call bonoff(pticod(d2_fonc),.false.)
        call bonoff(pticod(d3_fonc),.true.)
        dimf=3
   return
 CASE( 38)    ! action 38 [courbe_fonc]
        call bonoff(pticod(courbe_fonc),.true.)
        call bonoff(pticod(surface_fonc),.false.)
        choixf=icod
   return
 CASE( 39)    ! action 39 [surface_fonc]
        if(dimf.eq.3)then
          call bonoff(pticod(courbe_fonc),.false.)
          call bonoff(pticod(surface_fonc),.true.)
          choixf=icod
        endif
   return
 CASE( 40)    ! action 40 [cartesienne_fonc]
        call bonoff(pticod(cartesienne_fonc),.true.)
        call bonoff(pticod(spherique_fonc),.false.)
        call bonoff(pticod(cylindrique_fonc),.false.)
        typf=icod
   return
 CASE( 41)    ! action 41 [spherique_fonc]
        call bonoff(pticod(cartesienne_fonc),.false.)
        call bonoff(pticod(spherique_fonc),.true.)
        call bonoff(pticod(cylindrique_fonc),.false.)
        typf=icod
   return
 CASE( 42)    ! action 42 [cylindrique_fonc]
        if(dimf.eq.3)then
          call bonoff(pticod(cartesienne_fonc),.false.)
          call bonoff(pticod(spherique_fonc),.false.)
          call bonoff(pticod(cylindrique_fonc),.true.)
          typf=icod
        else
          call instxt(outfil,'NON!. Car il faut etre en dimension 3!')  #FR
c         call instxt(outfil,'NO!. You must be in dimention 3!')        #GB
          call afftxt(outfil)
          call dring
          return
        endif
   return
 CASE( 43)    ! action 43 [min1_fonc]
        minp(1)=min(valgr,maxp(1))
   return
 CASE( 44)    ! action 44 [max1_fonc]
        maxp(1)=max(valgr,minp(1))
   return
 CASE( 45)    ! action 45 [step1_fonc]
        stepp(1)=max(epsillon,min(valgr,maxp(1)-minp(1)))
   return
 CASE( 46)    ! action 46 [min2_fonc]
        minp(2)=min(valgr,maxp(2))
   return
 CASE( 47)    ! action 47 [max2_fonc]
        maxp(2)=max(valgr,minp(2))
   return
 CASE( 48)    ! action 48 [step2_fonc]
        stepp(2)=max(epsillon,min(valgr,maxp(2)-minp(2)))
   return
 CASE( 49)    ! action 49 [ini_equa1_fonc]
        affect=icod
        mess='?'
        if(ptofon.gt.0)then
          if(  dimobj(ptofon).eq.dimf
     +    .and.chfobj(ptofon).eq.choixf
     +    .and.tyfobj(ptofon).eq.typf
     +    )then
            mess=equobj(1,ptofon)(1:leqobj(1,ptofon))
           endif
        endif
        if(lequa(1).gt.1.and.equa(1)(1:1).ne.'1'
     +  .and.mess(1:1).eq.'?')then
          mess=equa(1)(1:lequa(1))
        elseif(mess(1:1).eq.'?')then
          if(dimf.eq.2)then
            if(choixf.eq.courbe_fonc)then
              if(typf.eq.cartesienne_fonc)then
                mess='x(u)=cos(u);'
              elseif(typf.eq.spherique_fonc)then
                mess='ro(u)=3+sin(u);'
              endif
            endif
          else  ! 3d
            if(choixf.eq.courbe_fonc)then
              if(typf.eq.cartesienne_fonc)then
                mess='x(u)=u;'
              elseif(typf.eq.spherique_fonc)then
                mess='ro(u)=u;'
              elseif(typf.eq.cylindrique_fonc)then
                mess='ro(u)=u;'
              endif
            else  ! surface
              if(typf.eq.cartesienne_fonc)then
                mess='x(u,v)=u+v;'
              elseif(typf.eq.spherique_fonc)then
                mess='ro(u,v)=1;'
              elseif(typf.eq.cylindrique_fonc)then
                mess='ro(u,v)=cos(u);'
              endif
            endif
          endif
        endif
        call instxt(outfil,mess)
        call afftxt(outfil)
        call inintx(ptin,mess)
   return
 CASE( 50)    ! action 50 [equa1_fonc]
          if(lstktx(pstktx).gt.0)then
            lequa(1)=lstktx(pstktx)
            equa(1)(1:lequa(1))=stktxt(pstktx)(1:lstktx(pstktx))
          else
            lequa(1)=1
            equa(1)=' '
          endif
          call setitm(pticod(equa1_fonc),equa(1)(1:lequa(1)))
        pstktx=0
        affect=-1
   return
 CASE( 51)    ! action 51 [ini_equa2_fonc]
        affect=icod
        mess='?'
        if(ptofon.gt.0)then
          if(  dimobj(ptofon).eq.dimf
     +    .and.chfobj(ptofon).eq.choixf
     +    .and.tyfobj(ptofon).eq.typf
     +    )then
            mess=equobj(2,ptofon)(1:leqobj(2,ptofon))
          endif
        endif
        if(lequa(2).gt.1.and.equa(2)(1:1).ne.'2'
     +  .and.mess(1:1).eq.'?')then
          mess=equa(2)(1:lequa(2))
        elseif(mess(1:1).eq.'?')then
          if(dimf.eq.2)then
            if(choixf.eq.courbe_fonc)then
              if(typf.eq.cartesienne_fonc)then
                mess='y(u)=sin(u);'
              elseif(typf.eq.spherique_fonc)then
                mess='theta(u)=u;'
              endif
            endif
          else  ! 3d
            if(choixf.eq.courbe_fonc)then
              if(typf.eq.cartesienne_fonc)then
                mess='y(u)=sin(u);'
              elseif(typf.eq.spherique_fonc)then
                mess='theta(u)=u;'
              elseif(typf.eq.cylindrique_fonc)then
                mess='theta(u)=u;'
              endif
            else  ! surface
              if(typf.eq.cartesienne_fonc)then
                mess='y(u,v)=u+v;'
              elseif(typf.eq.spherique_fonc)then
                mess='theta(u,v)=u;'
              elseif(typf.eq.cylindrique_fonc)then
                mess='theta(u,v)=sin(u);'
              endif
            endif
          endif
        endif
        call instxt(outfil,mess)
        call afftxt(outfil)
        call inintx(ptin,mess)
   return
 CASE( 52)    ! action 52 [equa2_fonc]
          if(lstktx(pstktx).gt.0)then
            lequa(2)=lstktx(pstktx)
            equa(2)(1:lequa(2))=stktxt(pstktx)(1:lstktx(pstktx))
          else
            lequa(2)=1
            equa(2)=' '
          endif
          call setitm(pticod(equa2_fonc),equa(2)(1:lequa(2)))
        pstktx=0
        affect=-1
   return
 CASE( 53)    ! action 53 [ini_equa3_fonc]
        affect=icod
        mess='?'
        if(dimf.eq.2)then
          mess='RIEN'
        else  ! 3d
          if(ptofon.gt.0)then
            if(  dimobj(ptofon).eq.dimf
     +      .and.chfobj(ptofon).eq.choixf
     +      .and.tyfobj(ptofon).eq.typf
     +      )then
              mess=equobj(3,ptofon)(1:leqobj(3,ptofon))
            endif
          endif
          if(lequa(3).gt.1.and.equa(3)(1:1).ne.'3'
     +    .and.mess(1:1).eq.'?')then
            mess=equa(3)(1:lequa(3))
          elseif(mess(1:1).eq.'?')then
            if(choixf.eq.courbe_fonc)then
              if(typf.eq.cartesienne_fonc)then
                mess='z(u)=u;'
              elseif(typf.eq.spherique_fonc)then
                mess='phi(u)=u;'
              elseif(typf.eq.cylindrique_fonc)then
                mess='z(u)=u;'
              endif
            else  ! surface
              if(typf.eq.cartesienne_fonc)then
                mess='z(u,v)=u+v;'
              elseif(typf.eq.spherique_fonc)then
                mess='phi(u,v)=v;'
              elseif(typf.eq.cylindrique_fonc)then
                mess='z(u,v)=v;'
              endif
            endif
          endif
        endif
        call instxt(outfil,mess)
        call afftxt(outfil)
        call inintx(ptin,mess)
   return
 CASE( 54)    ! action 54 [equa3_fonc]
          if(dimf.eq.3)then
            if(lstktx(pstktx).gt.0)then
              lequa(3)=lstktx(pstktx)
              equa(3)(1:lequa(3))=stktxt(pstktx)(1:lstktx(pstktx))
            else
              lequa(3)=1
              equa(3)=' '
            endif
          else
            call instxt(outfil,'NON!. Car il faut etre en dimension 3!')#FR
c           call instxt(outfil,'NO!. You must be in dimention 3!')      #GB
            call afftxt(outfil)
            call dring
            pstktx=0
            affect=-1
            return
          endif
          call setitm(pticod(equa3_fonc),equa(3)(1:lequa(3)))
        pstktx=0
        affect=-1
   return
 CASE( 55)    ! action 55 [ini_name_fonc]
        affect=icod 
   return
 CASE( 56)    ! action 56 [name_fonc]
          if(lstktx(pstktx).gt.0)then
            lnamf=lstktx(pstktx)
            namf(1:lnamf)=stktxt(pstktx)(1:lstktx(pstktx))
            j=0 ! suprime les blancs
            do i=1,lnamf  ! suprime les blancs dans le nom
              if(j.ne.0)namf(i-j:i-j)=namf(i:i)
              if(namf(i:i).eq.' ')then
                j=j+1
              endif
            enddo
            lnamf=lnamf-j
          else
            lnamf=1
            namf=' '
          endif
          call setitm(pticod(name_fonc),namf(1:lnamf))
        pstktx=0
        affect=-1
   return
 CASE( 57)    ! action 57 [next_fonc]
        k=0
90001   continue
c        print*,'on avait ptofon=',ptofon
        do i=ptofon+1,nbobj
          if(lnamobj(i).gt.0.and.typobj(i).eq.'fonc')then
            k=i
c            print*,k,'namf="',namobj(k)(1:lnamobj(k)),'"'
            goto 90002
          endif
        enddo
90002   continue
c        print*,'k=',k
        if(k.eq.0.and.ptofon.gt.0)then
          ptofon=0
          goto 90001
        endif
        ptofon=k
c        print*,'on choisi ptofon=',ptofon
        if(ptofon.gt.0)then
          typf=tyfobj(ptofon)
          choixf=chfobj(ptofon)
          lnamf=lnamobj(ptofon)
          namf=namobj(ptofon)(1:lnamf)
          do k=1,3
            lequa(k)=leqobj(k,ptofon)
            equa(k)=equobj(k,ptofon)
          enddo
          do k=1,2
            minp(k)=mipobj(k,ptofon)
            maxp(k)=mapobj(k,ptofon)
            stepp(k)=stpobj(k,ptofon)
          enddo
          dimf=dimobj(ptofon)
        endif
c        print*,'namf="',namf(1:lnamf),'"'
        call ini_fonc_aff
   return
 CASE( 58)    ! action 58 [creation_fonc]
          pto=find_obj(namf(1:lnamf),'fonc',topologie,dimf)
          if(pto.gt.0)then
            call instxt(outfil,
     +      'L''objet "'//namf(1:lnamf)//'" est deja present.')         #FR
c    +      'Object "'//namf(1:lnamf)//'" is still here.')              #GB
            call instxt(outfil,'Avec comme type: "FONC"')               #FR
c           call instxt(outfil,'With type: "FONC"')                     #GB
            call afftxt(outfil)
            call dring
            return  ! l'objet existe deja
          endif
          ptofon=get_obj()   ! demande une place de libre dans l'ensemble des objets
        if(tracet.ne.0)then
          write(tracet,*)' functions dimension ',dimf
          if(choixf.eq.courbe_fonc)then
            write(tracet,*)'      curve'
          elseif(choixf.eq.surface_fonc)then
            write(tracet,*)'      surface'
          endif
          if(typf.eq.cartesienne_fonc)then
            write(tracet,*)'      cartesienne'
          elseif(typf.eq.spherique_fonc)then
            write(tracet,*)'      spherical'
          elseif(typf.eq.cylindrique_fonc)then
            write(tracet,*)'      cylindrical'
          endif
          write(tracet,*)'        from',minp(1),',',minp(2)
          write(tracet,*)'        to',maxp(1),',',maxp(2)
          write(tracet,*)'        step',stepp(1),',',stepp(2)
          write(tracet,*)'        named ''',namf(1:lnamf),''''
          write(tracet,*)'     equations '
          do i=1,dimf
            if(lequa(i).gt.0)then
              if(i.eq.1)then
                write(tracet,*)'          ''',equa(i)(1:lequa(i)),''''
              else
                write(tracet,*)'         ,''',equa(i)(1:lequa(i)),''''
              endif
            endif
          enddo
        endif
   return
 CASE( 59)    ! action 59 [cree_gen_fonc]
        pto=ptofon
c        print*,'creation en ',ptofon,'  "',namf(1:lnamf),'"'
        if(pto.le.0)then
        call instxt(outfil,'FONCTION:ERREUR:Trop de noms crees.Abandon')#FR
c       call instxt(outfil,'FONCTION:ERROR:Too many created names.')    #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place
        endif
        lnamobj(pto)=lnamf
        namobj(pto)(1:lnamf)=namf(1:lnamf)       ! nom de l'objet
        call instxt(outfil,namf(1:lnamf))
        call afftxt(outfil)
        dimobj(pto)=dimf                 ! dimension de l'objet
        typage(pto)=topologie
        typobj(pto)='fonc'
        ns=3   ! nombre de sommets par element
        nf=0   ! nombre de faces par element
        na=3   ! nombre d'aretes par element
        if(dimf.eq.2)then
          extrem(1,3,pto)=0.
          extrem(2,3,pto)=0.
          if(choixf.eq.courbe_fonc)then
            ns=2
            na=1
            nbsobj(pto)=abs(maxp(1)-minp(1))/abs(stepp(1))+1
            nbeobj(pto)=abs(maxp(1)-minp(1))/abs(stepp(1))
          endif
        else
          if(choixf.eq.courbe_fonc)then
            ns=2
            na=1
            nbsobj(pto)=abs(maxp(1)-minp(1))/abs(stepp(1))+1
            nbeobj(pto)=abs(maxp(1)-minp(1))/abs(stepp(1))
          else  ! surface
            nbsobj(pto)=int(abs(maxp(1)-minp(1))/abs(stepp(1))+1)
     +                 *int(abs(maxp(2)-minp(2))/abs(stepp(2))+1)
            nbeobj(pto)=2*int(abs(maxp(1)-minp(1))/abs(stepp(1)))
     +                   *int(abs(maxp(2)-minp(2))/abs(stepp(2)))
          endif
        endif
c       allocation
        call alloc_obj(pto,status)
          if(status.ne.0)goto 20000
        call aldyalc(m,nbsobj(pto),adr1,'action adr1 [cree_gen_fonc]')  ! tableau de travail 1
          if(adr1.le.0)goto 20000 ! tableau de travail
        do i=1,nbeobj(pto)
          m(adnume(pto)+i-1)=0
        enddo
        do i=1,nbsobj(pto)
          m(adnum(pto)+i-1)=0
        enddo
        call gen_fonc(dimobj(pto),pto,nbsobj(pto),nbeobj(pto)
     + ,m(adtyp(pto)),m(adsom(pto)),m(adflg(pto)),m(adcoor(pto))
     + ,m(adr1),status,adcoor(pto)
     + ,m(advoi(pto)),m(adrefe(pto)),m(adreff(pto)),m(adrefs(pto)) )
        call aldydl(m,adr1)
        if(status.ne.0)then
          call instxt(outfil,'ERREUR dans generation fonction')         #FR
c         call instxt(outfil,'ERROR in function generation')            #GB
          call afftxt(outfil)
          goto 20000
        endif
        if(ptofon.gt.0)then
          tyfobj(ptofon)=typf
          chfobj(ptofon)=choixf
          lnamobj(ptofon)=lnamf
          namobj(ptofon)=namf(1:lnamf)
          do k=1,3
            leqobj(k,ptofon)=lequa(k)
            equobj(k,ptofon)=equa(k)
          enddo
          do k=1,2
            mipobj(k,ptofon) =minp(k)
            mapobj(k,ptofon) =maxp(k)
            stpobj(k,ptofon)=stepp(k)
          enddo
          dimobj(ptofon)=dimf
        endif
c        do k=1,3
c          lequa(k)=0
c        enddo
        return
20000 continue ! erreurs d'allocation
      call instxt(outfil,'FONCTION A DETECTE UNE ERREUR D''ALLOCATION:')#FR
      call instxt(outfil,'ON DESALOUE')                                 #FR
c     call instxt(outfil,'FUNCTION  DETECTED ALLOCATOR ERROR:')         #GB
c     call instxt(outfil,'WE DEALLOCATE')                               #GB
      call afftxt(outfil)
      call dring
      status=1
      lnamobj(pto)=0
      call de_alloc(pto)
      if(adr1.gt.0)call aldydl(m,adr1)
      call aldyimc(m)    ! etat du super tableau
   return
 CASE( 60)    ! action 60 [generation_fonc]
        if(ptofon.le.0)then
          ptofon=get_obj()   ! demande une place de libre dans l'ensemble des objets
        endif
        if(tracet.ne.0)then
          write(tracet,*)' functions dimension ',dimf
          if(choixf.eq.courbe_fonc)then
            write(tracet,*)'      curve'
          elseif(choixf.eq.surface_fonc)then
            write(tracet,*)'      surface'
          endif
          if(typf.eq.cartesienne_fonc)then
            write(tracet,*)'      cartesienne'
          elseif(typf.eq.spherique_fonc)then
            write(tracet,*)'      spherical'
          elseif(typf.eq.cylindrique_fonc)then
            write(tracet,*)'      cylindrical'
          endif
          write(tracet,*)'        from',minp(1),',',minp(2)
          write(tracet,*)'        to',maxp(1),',',maxp(2)
          write(tracet,*)'        step',stepp(1),',',stepp(2)
          write(tracet,*)'        named ''',namf(1:lnamf),''''
          write(tracet,*)'     equations '
          do i=1,dimf
            if(lequa(i).gt.0)then
              if(i.eq.1)then
                write(tracet,*)'          ''',equa(i)(1:lequa(i)),''''
              else
                write(tracet,*)'         ,''',equa(i)(1:lequa(i)),''''
              endif
            endif
          enddo
        endif
   return
 CASE( 61)    ! action 61 [call_comment_voir]
      call ini_com_voir  ! mise a jour eventuelle
      call pushmn('comment_voir')
      call inivsd
   return
 CASE( 62)    ! action 62 [verif_cvoir]
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: COMMENT_VOIR: PAS DE FENETRE MARQUEE: ABANDON')          #FR
c    +'ERROR: HOW2LOOK: NO MARK WINDOW: WE LEAVE ')                     #GB
        call afftxt(outfil)
        call dring
        return
      endif
      ptoc=ptocc(fmark)    ! pointeur sur occurence
      if(ptoc.le.0)then
        call instxt(outfil,
     +  'ERREUR: IL N''Y A PAS D''OBJET DANS LA FENETRE: ABANDON')      #FR
c    +  'ERROR: THERE NO OBJECT IN THAT WINDOW: WE LEAVE')              #GB
        call afftxt(outfil)
        call dring
        return
      endif
99981     continue
      if(ptoc.ne.0)then
        pto=ptobj(ptoc)   ! pointeur sur objet
        if(typage(pto).eq.topologie)then  ! extremes valables uniquement dans ces cas
           return
        endif
        ptoc=nxtocc(ptoc)
        goto 99981
      endif
      call instxt(outfil,'ERREUR: Il faut une msh2 | msh3 | coor | mesh'#FR
c     call instxt(outfil,'ERROR: We need  msh2 | msh3 | coor | mesh'    #GB
     +                     //'| nopo | geom | emc2 (topologie)')
      call instxt(outfil,' pour pouvoir definir COMMENT VOIR')          #FR
c     call instxt(outfil,' to defined HOW TO LOOK')                     #GB
      call afftxt(outfil)
      call dring
   return
 CASE( 63)    ! action 63 [vshrink]
c       shrink /facette
        shrink(fmark)=valgr
        if(tracet.ne.0)then
          write(tracet,*)' how2look shrink ',valgr
        endif
   return
 CASE( 64)    ! action 64 [wshrink]
c       shrink /objet
        vshrnk(fmark)=valgr
        if(tracet.ne.0)then
          write(tracet,*)' how2look v_shrink ',valgr
        endif
   return
 CASE( 65)    ! action 65 [voir_quoi]
        if(qvoir(fmark).eq.faces_vues)then
          qvoir(fmark)=faces_cachees
          if(tracet.ne.0)then
            write(tracet,*)' how2look faces_cachees'
          endif
        elseif(qvoir(fmark).eq.faces_cachees)then
          qvoir(fmark)=peau_traits
          if(tracet.ne.0)then
            write(tracet,*)' how2look line_skin'
          endif
        elseif(qvoir(fmark).eq.peau_traits)then
          qvoir(fmark)=pas_peau
          if(tracet.ne.0)then
            write(tracet,*)' how2look no_skin'
          endif
        elseif(qvoir(fmark).eq.pas_peau)then
          qvoir(fmark)=faces_vues
          if(tracet.ne.0)then
            write(tracet,*)' how2look faces_vues'
          endif
        endif
        call ini402
   return
 CASE( 66)    ! action 66 [coplanaritee]
        coplan(fmark)=valgr ! angle en degres
        if(tracet.ne.0)then
          write(tracet,*)' how2look coplanarity ',valgr
        endif
   return
 CASE( 67)    ! action 67 [suround]
        surnd(fmark)=.not.surnd(fmark)
        call bonoff(pticod(suround),surnd(fmark))
        if(tracet.ne.0)then
          if(surnd(fmark))then
            write(tracet,*)' how2look box .true.'
          else
            write(tracet,*)' how2look box .false.'
          endif
        endif
   return
 CASE( 68)    ! action 68 [type_trait_voir]
        if(drwtra(fmark).eq.continue)then
          drwtra(fmark)=pointille
        elseif(drwtra(fmark).eq.pointille)then
          drwtra(fmark)=tirete
        elseif(drwtra(fmark).eq.tirete)then
          drwtra(fmark)=mixte
        elseif(drwtra(fmark).eq.mixte)then
          drwtra(fmark)=transparent
        elseif(drwtra(fmark).eq.transparent)then
          drwtra(fmark)=continue
        endif
        call ini404
   return
 CASE( 69)    ! action 69 [type_trace_voir]
        if(typtra(fmark).eq.numeros)then
          typtra(fmark)=references
        elseif(typtra(fmark).eq.references)then
          typtra(fmark)=aucun
        elseif(typtra(fmark).eq.aucun)then
          typtra(fmark)=numeros
        endif
        call ini406
        call ini407
   return
 CASE( 70)    ! action 70 [trace_voir]
        if(typtra(fmark).eq.aucun)then
          call instxt(outfil,'Il n''y a pas de numeros a tracer!')      #FR
c         call instxt(outfil,'There is no number to trace!')            #GB
          call afftxt(outfil)
          call dring
          k=0
          if(tracet.ne.0)then
            write(tracet,*)' how2look nothing all'
          endif
        elseif(typtra(fmark).eq.numeros)then
          k=1
          if(tracet.ne.0)then
            write(tracet,*)' how2look numbers'
          endif
        elseif(typtra(fmark).eq.references)then
          k=2
          if(tracet.ne.0)then
            write(tracet,*)' how2look references'
          endif
        endif
        if(k.gt.0)then
          if(numtra(k,fmark).eq.noeuds)then
            numtra(k,fmark)=aretes
            if(tracet.ne.0)then
              write(tracet,*)'                        edges'
            endif
          elseif(numtra(k,fmark).eq.aretes)then
            numtra(k,fmark)=faces
            if(tracet.ne.0)then
              write(tracet,*)'                        faces'
            endif
          elseif(numtra(k,fmark).eq.faces)then
            numtra(k,fmark)=sous_dom
            if(tracet.ne.0)then
              write(tracet,*)'                        domains'
            endif
          elseif(numtra(k,fmark).eq.sous_dom)then
            numtra(k,fmark)=tout
            if(tracet.ne.0)then
              write(tracet,*)'                        all'
            endif
          elseif(numtra(k,fmark).eq.tout)then
            numtra(k,fmark)=-abs(valgr)  ! en negatif pour le numero particilier
            if(tracet.ne.0)then
              write(tracet,*)'                        ',-abs(valgr)
            endif
          elseif(numtra(k,fmark).le.0)then
            numtra(k,fmark)=noeuds
            if(tracet.ne.0)then
              write(tracet,*)'                        nodes'
            endif
          endif
        endif
        call ini407
   return
 CASE( 71)    ! action 71 [voirsousdoms]
         if(ltext.le.0)then
           ltext=1
           text(1:1)='0'
         endif
         opt=-1
         k=lgscan(opt,identt,lident,rrval,text(1:ltext)//';'
     +      ,status,ptt)
         opt=0
         k=0
         valnu=1.  ! signe des references
567      continue
         j=lgscan(opt,identt,lident,rrval,text(1:ltext)//';',status,ptt)
         if(j.eq.300)then  ! un nombre entier
           k=min(k+1,maxref)
           filtref(k,fmark)=min(rrval,2.d0**30)*valnu
           valnu=1.  ! signe des references
           goto 567
         elseif(j.eq.ichar('-'))then
           valnu=-1.
           goto 567
         elseif(j.ne.ichar(';'))then
           valnu=1.  ! signe des references
           goto 567
         endif
         call heapi(filtref(1,fmark),k)
c        supression des doubles
         j=0
         do i=2,k
           filtref(i-j,fmark)=filtref(i,fmark)
           if(filtref(i-j-1,fmark).eq.filtref(i-j,fmark))then
             j=j+1
           endif
         enddo
         k=k-j
c        supression de ceux qui ne sont pas  dans la liste des sous domaines
         j=0
         call  xtrefe(tab,j)
         l=0
         do i=1,k
           filtref(i-l,fmark)=filtref(i,fmark)
           i3=0
           do i1=1,min(j,maxref)
             if(filtref(i,fmark).eq.tab(i1))then
               i3=1
             endif
           enddo
           if(i3.eq.0) l=l+1
         enddo
         k=k-l
         if(tracet.ne.0)then
           if(k.lt.1)then
             write(tracet,*)' how2look sub_domains '
           else
             write(tracet,*)' how2look sub_domains '
     +         ,filtref(1,fmark),(',',filtref(i,fmark),i=2,k)
           endif
         endif
         if(k.lt.maxref)then
           k=k+1
           filtref(k,fmark)=fin
         endif
         call inivsd
   return
 CASE( 72)    ! action 72 [numsdom]
        if(ltext.le.0)then
          text(1:1)='0'
          ltext=1
        endif
c        print*,'numero particulier="',text(1:ltext),'"'
        status=ok
        valgr=lgqnu(text(1:ltext),status,outfil)
        valnu=max(valgr,0.)
        if(status.ne.0)then
          call instxt(outfil,'ERREUR:COMMENT_VOIR: Numero incorrect')   #FR
c         call instxt(outfil,'ERROR:HOW TO LOOK: Wrong number')         #GB
          call afftxt(outfil)
          call dring
          return
        endif
        if(typtra(fmark).eq.numeros)then
          numtra(1,fmark)=-abs(valnu)  ! en negatif pour le numero particulier
c          print*,'numero de noeud a voir=',abs(valnu)
        elseif(typtra(fmark).eq.references)then
          numtra(2,fmark)=-abs(valnu)  ! en negatif pour le numero particulier
c          print*,'numero de references a voir=',abs(valnu)
        endif
        call ini407
   return
 CASE( 73)    ! action 73 [coupe]
        if(cutbd(fmark).eq.coupe)then
          cutbd(fmark)=coupe+1
          if(tracet.ne.0)then
            write(tracet,*)' no_cut'
          endif
        else
          cutbd(fmark)=coupe
        endif
        call ini405
   return
 CASE( 74)    ! action 74 [coul_arete]
        rr=r(coltrt(fmark))
        vv=v(coltrt(fmark))
        bb=b(coltrt(fmark))
        call couleur(rr,vv,bb,outfil,'fmenus')
        coltrt(fmark)=zfndtc(rr,vv,bb,r,v,b,nbcolo)
        if(tracet.ne.0)then
          write(tracet,*)' color_edge'
        endif
   return
 CASE( 75)    ! action 75 [coul_faces]
        rr=r(colfac(fmark))
        vv=v(colfac(fmark))
        bb=b(colfac(fmark))
        call couleur(rr,vv,bb,outfil,'fmenus')
        colfac(fmark)=zfndtc(rr,vv,bb,r,v,b,nbcolo)
        if(tracet.ne.0)then
          write(tracet,*)' color_face'
        endif
   return
 CASE( 76)    ! action 76 [coul_texte]
        call colbut(ptecran,colfnd,coltxt)
        rr=r(coltxt)
        vv=v(coltxt)
        bb=b(coltxt)
        call couleur(rr,vv,bb,outfil,'fmenus')
        coltxt=zfndtc(rr,vv,bb,r,v,b,nbcolo)
        call setcbt(ptecran,colfnd,coltxt)
        if(tracet.ne.0)then
          write(tracet,*)' color_text'
        endif
   return
 CASE( 77)    ! action 77 [def_coupe]
         call ini_coupe
         call pushmn('def_coupe')
         call aff_equa(pticod(equa_plan))
   return
 CASE( 78)    ! action 78 [equaplan]
      if(fmark.le.0)then
        pstktx=0
        call instxt(outfil,
     +'ERREUR: EQUAPLAN: PAS DE FENETRE MARQUEE: ABANDON')              #FR
c    +'ERROR: EQUAPLAN: NO MARK WINDOW: WE LEAVE')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(pstktx.ne.dimfen(fmark)+1)then     ! si pas asser de coefs on ne fait rien
        return
      endif
      call equaplan
      if(tracet.ne.0)then
        write(tracet,*)' def_cut plan '
     +      ,(planco(i,fmark),',',i=1,dimfen(fmark))
     +      ,planco(dimfen(fmark)+1,fmark)
      endif
   return
 CASE( 79)    ! action 79 [pushxyz]
c     conversion em % fenetre
      xxcp= (xxcm-f(1,fmark))/(f(2,fmark)-f(1,fmark))   ! empile les coordonnees du clique en % de l'ecran
      yycp= (yycm-f(3,fmark))/(f(4,fmark)-f(3,fmark))   ! empile les coordonnees du clique en % de l'ecran
      call pushxyz(.false.,xxcp,yycp)
   return
 CASE( 80)    ! action 80 [plan3p]
      call plan3p(res)
      if(tracet.ne.0.and.res.ne.0)then
        write(tracet,*)' def_cut plan '
     +       ,(planco(i,fmark),',',i=1,dimfen(fmark))
     +      ,planco(dimfen(fmark)+1,fmark)
      endif
   return
 CASE( 81)    ! action 81 [xpushxyz]
c     conversion em % fenetre
      xxcp= (xxcm-f(1,fmark))/(f(2,fmark)-f(1,fmark))   ! empile les coordonnees du clique en % de l'ecran
      yycp= (yycm-f(3,fmark))/(f(4,fmark)-f(3,fmark))   ! empile les coordonnees du clique en % de l'ecran
      call pushxyz(.true.,xxcp,yycp)  ! points les plus proche d'un point du maillage
   return
 CASE( 82)    ! action 82 [plan3c]
      call plan3c(res) ! plan passant par 3 points donnes par leurs coordonnees
      if(tracet.ne.0.and.res.ne.0)then
        write(tracet,*)' def_cut plan '
     +       ,(planco(i,fmark),',',i=1,dimfen(fmark))
     +      ,planco(dimfen(fmark)+1,fmark)
      endif
   return
 CASE( 83)    ! action 83 [aff_coupe]
      call mode_coupe ! mode d'affichage de la coupe
      if(modcut(fmark).eq.opaque_cut)Then
        if(tracet.ne.0)then
          write(tracet,*)' def_cut opaque '
        endif
      elseif(modcut(fmark).eq.transpar_cut)then
        if(tracet.ne.0)then
          write(tracet,*)' def_cut transparent '
        endif
      elseif(modcut(fmark).eq.section_cut)then
        if(tracet.ne.0)then
          write(tracet,*)' def_cut section '
        endif
      endif
   return
 CASE( 84)    ! action 84 [gen_section]
      if(tracet.ne.0)then
        write(tracet,*)' def_cut generation section '
      endif
      call gen_sections(0)
   return
 CASE( 85)    ! action 85 [gen_coupe]
      if(tracet.ne.0)then
        write(tracet,*)' def_cut generation cut '
      endif
       call gen_sections(1)
   return
 CASE( 86)    ! action 86 [call_decor]
      if(fmark.le.0)return
      call ini_decor
      call pushmn('decoration')
      ctypc=.false.   ! coord % fenetre
   return
 CASE( 87)    ! action 87 [verif_decor]
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: DECORATION: PAS DE FENETRE MARQUEE: ABANDON')            #FR
c    +'ERROR: DECORATION: NO MARK WINDOW: WE LEAVE')                    #GB
        call afftxt(outfil)
        call dring
        return
      endif
      call colbut(ptecran,colfnd,coltxt)
   return
 CASE( 88)    ! action 88 [c_typ_coord]
        ctypc=.not.ctypc
        if(ctypc)then
          call setitm(ptbut,'Coord\\Utilisateur')
        else
          call setitm(ptbut,'Coord %\\Fenetre')
        endif
   return
 CASE( 89)    ! action 89 [screen]
c     empile le point
      if(  xxcm.lt.f(1,fmark).or.xxcm.gt.f(2,fmark)
     +   .or.yycm.lt.f(3,fmark).or.yycm.gt.f(4,fmark)  )then
          call instxt(outfil,
     +   'ERREUR: DECORATION: CLIQUE HORS DE LA FENETRE MARQUEE!')      #FR
c    +   'ERROR: DECORATION: CLICK OUT OF MARKED WINDOW!')              #GB
          call afftxt(outfil)
          call dring
          return
      endif
c     conversion em % fenetre
      xxcp= (xxcm-f(1,fmark))/(f(2,fmark)-f(1,fmark))   ! empile les coordonnees du clique en % de l'ecran
      yycp= (yycm-f(3,fmark))/(f(4,fmark)-f(3,fmark))   ! empile les coordonnees du clique en % de l'ecran
      cpxy=mod(cpxy+1,2)
      tyccom(cpxy)=0   ! coord % fenetre
      if(ctypc)then
        tyccom(cpxy)=1   ! coord utilisateur
c       conversion en unitees utilisateur
        if(dimfen(fmark).eq.2)then
          call qmsq(masque(1,fmark),f(1,fmark),msq)
        else
          if(alpha(fmark).eq.0.)then
            call qmsq(masque(1,fmark),f(1,fmark),msq)
          else
            dx=f(2,fmark)-f(1,fmark)
            dy=f(4,fmark)-f(3,fmark)
            bbeta=atan(dy/dx*tan(alpha(fmark)))
            masque(1,fmark)=-tan(alpha(fmark))
            masque(2,fmark)=tan(alpha(fmark))
            masque(3,fmark)=-tan(bbeta)
            masque(4,fmark)=tan(bbeta)
            call qmsq(masque(1,fmark),f(1,fmark),msq)
          endif
        endif
        xxcp=msq(1)+(msq(2)-msq(1))*xxcp
        yycp=msq(3)+(msq(4)-msq(3))*yycp
      endif
      cxxc(cpxy)=xxcp
      cyyc(cpxy)=yycp
   return
 CASE( 90)    ! action 90 [c_couleur]
      adrc=hitcom(cxxc(cpxy),cyyc(cpxy),tyccom(cpxy),res)
      cpxy=0
      if(adrc.le.0)then
        call instxt(outfil,
     +   'ERREUR: EDIT DECORATION: MAUVAISE DESIGNATION!')              #FR
c    +   'ERROR: EDIT DECORATION: WRONG PICKING!')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
        call affcom(0,adrc,fmark)     ! effacer le decoration
        cocomm(1,adrc)=coucom(1)
        cocomm(2,adrc)=coucom(2)
        cocomm(3,adrc)=coucom(3)
        call affcom(1,adrc,fmark)    ! tracer le decoration
   return
 CASE( 91)    ! action 91 [c_trace]
      if(adrc.le.0)return
      if(tracet.ne.0)then
        j=adcomm(fmark)
        i=0
50022  continue
       if(j.gt.0)then
         i=i+1
         if(j.ne.adrc)then
           j=lkcomm(j)
           goto 50022
         endif
       endif
       write(tracet,*)' decorations ',i
       typccc(0)=' '
       ccc(0)=100.
       typccc(1)=' '
       ccc(1)=100.
       if(tccomm(0,adrc).eq.1)then
         typccc(0)='util'
         ccc(0)=1.
       endif
       if(tccomm(1,adrc).eq.1)then
         typccc(1)='util'
         ccc(1)=1.
       endif
       if(chcomm(adrc).eq.ctext)then
         write(tracet,*)'  text ''',comm(adrc)(1:lcomm(adrc)),''''
           write(tracet,*)'  at ',typccc(0),ccc(0)*p1comm(1,adrc)
     +                                 ,',',ccc(0)*p1comm(2,adrc)
         write(tracet,*)'  size',szcomm(adrc)
         write(tracet,*)'  angle',sscomm(adrc)
         write(tracet,*)'  centring',ctcomm(1,adrc),',',ctcomm(2,adrc)
         write(tracet,*)'  thick',thcomm(adrc)
         write(tracet,*)'  draw_style',tycomm(adrc)
         write(tracet,*)'  color',cocomm(1,adrc)
     +                     ,(' ,',cocomm(i,adrc),i=2,3)
        elseif(chcomm(adrc).eq.ctrait)then
         write(tracet,*)'  line from ',typccc(0),ccc(0)*p1comm(1,adrc)
     +                                     ,' ,',ccc(0)*p1comm(2,adrc)
     +                         ,' to ',typccc(1),ccc(1)*p2comm(1,adrc)
     +                                     ,' ,',ccc(1)*p2comm(2,adrc)
         write(tracet,*)'  thick',thcomm(adrc)
         write(tracet,*)'  draw_style',tycomm(adrc)
         write(tracet,*)'  color',cocomm(1,adrc)
     +                     ,(' ,',cocomm(i,adrc),i=2,3)
        elseif(chcomm(adrc).eq.ccad)then
         write(tracet,*)'  box  from ',typccc(0),ccc(0)*p1comm(1,adrc)
     +                                     ,' ,',ccc(0)*p1comm(2,adrc)
     +                         ,' to ',typccc(1),ccc(1)*p2comm(1,adrc)
     +                                     ,' ,',ccc(1)*p2comm(2,adrc)
         write(tracet,*)'  thick',thcomm(adrc)
         write(tracet,*)'  draw_style',tycomm(adrc)
         write(tracet,*)'  color',cocomm(1,adrc)
     +                     ,(' ,',cocomm(i,adrc),i=2,3)
        elseif(chcomm(adrc).eq.ciso)then
         write(tracet,*)'  iso  from ',typccc(0),ccc(0)*p1comm(1,adrc)
     +                                     ,' ,',ccc(0)*p1comm(2,adrc)
     +                         ,' to ',typccc(1),ccc(1)*p2comm(1,adrc)
     +                                     ,' ,',ccc(1)*p2comm(2,adrc)
        elseif(chcomm(adrc).eq.caxe)then
         write(tracet,*)'  axe  from ',typccc(0),ccc(0)*p1comm(1,adrc)
     +                                     ,' ,',ccc(0)*p1comm(2,adrc)
     +                         ,' to ',typccc(1),ccc(1)*p2comm(1,adrc)
     +                                     ,' ,',ccc(1)*p2comm(2,adrc)
         write(tracet,*)'  thick',thcomm(adrc)
         write(tracet,*)'  draw_style',tycomm(adrc)
         write(tracet,*)'  color',cocomm(1,adrc)
     +                     ,(' ,',cocomm(i,adrc),i=2,3)
        endif
      endif
   return
 CASE( 92)    ! action 92 [c_type]
      adrc=hitcom(cxxc(cpxy),cyyc(cpxy),tyccom(cpxy),res)
      cpxy=0
      if(adrc.le.0)then
        call instxt(outfil,
     +   'ERREUR: EDIT DECORATION: MAUVAISE DESIGNATION!')              #FR
c    +   'ERROR: EDIT DECORATION: WRONG PICKING!')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      call affcom(0,adrc,fmark)     ! effacer le decoration
      tycomm(adrc)=typcom
      call affcom(1,adrc,fmark)    ! tracer le decoration
   return
 CASE( 93)    ! action 93 [c_thick]
      adrc=hitcom(cxxc(cpxy),cyyc(cpxy),tyccom(cpxy),res)
      cpxy=0
      if(adrc.le.0)then
        call instxt(outfil,
     +   'ERREUR: EDIT DECORATION: MAUVAISE DESIGNATION!')              #FR
c    +   'ERROR: EDIT DECORATION: WRONG PICKING!')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
        call affcom(0,adrc,fmark)     ! effacer le decoration
        thcomm(adrc)=thicom
        call affcom(1,adrc,fmark)    ! tracer le decoration
   return
 CASE( 94)    ! action 94 [c_centrage_x]
      adrc=hitcom(cxxc(cpxy),cyyc(cpxy),tyccom(cpxy),res)
      cpxy=0
      if(adrc.le.0)then
        call instxt(outfil,
     +   'ERREUR: EDIT DECORATION: MAUVAISE DESIGNATION!')              #FR
c    +   'ERROR: EDIT DECORATION: WRONG PICKING!')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
        call affcom(0,adrc,fmark)     ! effacer le decoration
        ctcomm(1,adrc)=ctxcom
        ctcomm(2,adrc)=ctycom
        call affcom(1,adrc,fmark)    ! tracer le decoration
   return
 CASE( 95)    ! action 95 [c_centrage_y]
      adrc=hitcom(cxxc(cpxy),cyyc(cpxy),tyccom(cpxy),res)
      cpxy=0
      if(adrc.le.0)then
        call instxt(outfil,
     +   'ERREUR: EDIT DECORATION: MAUVAISE DESIGNATION!')              #FR
c    +   'ERROR: EDIT DECORATION: WRONG PICKING!')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
        call affcom(0,adrc,fmark)     ! effacer le decoration
        ctcomm(1,adrc)=ctxcom
        ctcomm(2,adrc)=ctycom
        call affcom(1,adrc,fmark)    ! tracer le decoration
   return
 CASE( 96)    ! action 96 [c_taille]
      adrc=hitcom(cxxc(cpxy),cyyc(cpxy),tyccom(cpxy),res)
      cpxy=0
      if(adrc.le.0)then
        call instxt(outfil,
     +   'ERREUR: EDIT DECORATION: MAUVAISE DESIGNATION!')              #FR
c    +   'ERROR: EDIT DECORATION: WRONG PICKING!')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      call affcom(0,adrc,fmark)     ! effacer le decoration
      szcomm(adrc)=sizcom
      call affcom(1,adrc,fmark)    ! tracer le decoration
   return
 CASE( 97)    ! action 97 [c_angle]
      adrc=hitcom(cxxc(cpxy),cyyc(cpxy),tyccom(cpxy),res)
      cpxy=0
      if(adrc.le.0)then
        call instxt(outfil,
     +   'ERREUR: EDIT DECORATION: MAUVAISE DESIGNATION!')              #FR
c    +   'ERROR: EDIT DECORATION: WRONG PICKING!')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
        call affcom(0,adrc,fmark)     ! effacer le decoration
        sscomm(adrc)=pi*angcom/180.
        call affcom(1,adrc,fmark)    ! tracer le decoration
   return
 CASE( 98)    ! action 98 [c_creer]
        if(frcomm.le.0)then
          call instxt(outfil,
     +   'ERREUR: CREER DECORATION: PLUS DE PLACE LIBRE!')              #FR
c    +   'ERREUR: CREER DECORATION: NO MORE ROOM!')                     #GB
          call afftxt(outfil)
          call dring
          return
        endif
        if(chxcom.eq.ctext)then
          if(pstktx.le.0)then
            return
          endif
          if(lstktx(pstktx).le.0)then
            return
          endif
        else
          if(cpxy.ne.0)then
            return
          endif
        endif
c       recherche de la fin de liste ou d'une decoration vide
        adrc=adcomm(fmark)
        i=0
50023   continue
        if(adrc.gt.0)then
          i=adrc  ! precedant de adrc
          if(chcomm(i).eq.vide)then
            goto 50024  ! decoration de vide
          else
            adrc=lkcomm(adrc)
            goto 50023
          endif
        endif
c       on alloue une decoration
        adrc=frcomm     ! prend une decoration dans la free liste
        if(adrc.le.0)then
          call instxt(outfil,
     +   'ERREUR: CREER DECORATION: PLUS DE PLACE LIBRE!')              #FR
c    +   'ERREUR: CREER DECORATION: NO MORE ROOM!')                     #GB
          call afftxt(outfil)
          call dring
          return
        endif
        frcomm=lkcomm(frcomm)       ! alloue un decoration
        lkcomm(adrc)=0   ! mark fin de liste
        chcomm(adrc)=vide      ! decoration vide
c       on la chaine sur la fenetre , a la fin de la liste
        if(i.ne.0)then
          lkcomm(i)=adrc
        else
          adcomm(fmark)=adrc
        endif
50024   continue
        p1comm(1,adrc)=cxxc(cpxy)
        p1comm(2,adrc)=cyyc(cpxy)
        p1comm(3,adrc)=0.
        chcomm(adrc)=chxcom
        szcomm(adrc)=sizcom
        ctcomm(1,adrc)=ctxcom
        ctcomm(2,adrc)=ctycom
        sscomm(adrc)=pi*angcom/180.
        cocomm(1,adrc)=coucom(1)
        cocomm(2,adrc)=coucom(2)
        cocomm(3,adrc)=coucom(3)
        do j=1,3     ! extrema graduation axes
          gdcomm(1,j,adrc)=grdcom(1,j)
          gdcomm(2,j,adrc)=grdcom(2,j)
        enddo
        tycomm(adrc)=typcom
        thcomm(adrc)=thicom
        tccomm(cpxy,adrc)=tyccom(cpxy)
        if(chcomm(adrc).eq.ctext)then
          lcomm(adrc)=lstktx(pstktx)
          comm(adrc)(1:lcomm(adrc))=stktxt(pstktx)(1:lcomm(adrc))
          tccomm(0,adrc)=tyccom(cpxy)
        elseif(chcomm(adrc).eq.ctrait)then
          cpxy=mod(cpxy+1,2)
          p2comm(1,adrc)=cxxc(cpxy)
          p2comm(2,adrc)=cyyc(cpxy)
          tccomm(cpxy,adrc)=tyccom(cpxy)
        elseif(chcomm(adrc).eq.ccad
     +  .or.chcomm(adrc).eq.ciso
     +  .or.chcomm(adrc).eq.caxe
     +  )then
          cpxy=mod(cpxy+1,2)
          p2comm(1,adrc)=cxxc(cpxy)
          p2comm(2,adrc)=cyyc(cpxy)
          p2comm(3,adrc)=1.
          tccomm(cpxy,adrc)=tyccom(cpxy)
          if(p2comm(1,adrc).lt.p1comm(1,adrc))then
            dx=p2comm(1,adrc)
            p2comm(1,adrc)=p1comm(1,adrc)
            p1comm(1,adrc)=dx
          endif
          if(p2comm(2,adrc).lt.p1comm(2,adrc))then
            dx=p2comm(2,adrc)
            p2comm(2,adrc)=p1comm(2,adrc)
            p1comm(2,adrc)=dx
          endif
          if(p2comm(3,adrc).lt.p1comm(3,adrc))then
            dx=p2comm(3,adrc)
            p2comm(3,adrc)=p1comm(3,adrc)
            p1comm(3,adrc)=dx
          endif
        endif
        cpxy=0
        call affcom(1,adrc,fmark)    ! tracer le decoration
   return
 CASE( 99)    ! action 99 [c_bouger]
      adrc=hitcom(cxxc(mod(cpxy+1,2)),cyyc(mod(cpxy+1,2))
     +         ,tyccom(mod(cpxy+1,2)),res) ! le precedent
c      print*,'res=',res,' cpxy=',cpxy
      if(adrc.le.0)then
          call instxt(outfil,
     +   'ERREUR: MOVE DECORATION: MAUVAISE DESIGNATION!')              #FR
c    +   'ERROR: MOVE DECORATION: WRONG PICKING!')                      #GB
          call afftxt(outfil)
          call dring
          return
      endif
      call affcom(0,adrc,fmark)  ! effacer la decoration
      if(res.eq.1)then
          vvv(1)=cxxc(cpxy)-p1comm(1,adrc)
          vvv(2)=cyyc(cpxy)-p1comm(2,adrc)
      elseif(res.eq.2)then
          vvv(1)=cxxc(cpxy)-p2comm(1,adrc)
          vvv(2)=cyyc(cpxy)-p1comm(2,adrc)
      elseif(res.eq.3)then
          vvv(1)=cxxc(cpxy)-p2comm(1,adrc)
          vvv(2)=cyyc(cpxy)-p2comm(2,adrc)
      elseif(res.eq.4)then
          vvv(1)=cxxc(cpxy)-p1comm(1,adrc)
          vvv(2)=cyyc(cpxy)-p2comm(2,adrc)
      endif
      do k=1,2
          p1comm(k,adrc)=p1comm(k,adrc)+vvv(k)
          p2comm(k,adrc)=p2comm(k,adrc)+vvv(k)
      enddo
      call affcom(1,adrc,fmark)  ! tracer la decoration
      cpxy=0
   return
 CASE( 100)    ! action 100 [c_modifier]
      adrc=hitcom(cxxc(mod(cpxy+1,2)),cyyc(mod(cpxy+1,2))
     +         ,tyccom(mod(cpxy+1,2)),res) ! le precedent
c      print*,'res=',res,' cpxy=',cpxy
      if(adrc.le.0)then
        call instxt(outfil,
     +   'ERREUR: MODIFIER DECORATION: MAUVAISE DESIGNATION!')          #FR
c    +   'ERROR: MODIFIER DECORATION: WRONG PICKING!')                  #GB
          call afftxt(outfil)
          call dring
          return
        endif
        call affcom(0,adrc,fmark)    ! effacer le decoration
        cocomm(1,adrc)=coucom(1)
        cocomm(2,adrc)=coucom(2)
        cocomm(3,adrc)=coucom(3)
        do j=1,3     ! extrema graduation axes
          gdcomm(1,j,adrc)=grdcom(1,j)
          gdcomm(2,j,adrc)=grdcom(2,j)
        enddo
        tycomm(adrc)=typcom
        thcomm(adrc)=thicom
        szcomm(adrc)=sizcom
        ctcomm(1,adrc)=ctxcom
        ctcomm(2,adrc)=ctycom
        sscomm(adrc)=pi*angcom/180.
        tccomm(cpxy,adrc)=tyccom(cpxy)
        if(res.eq.1)then
          p1comm(1,adrc)=cxxc(cpxy)
          p1comm(2,adrc)=cyyc(cpxy)
        elseif(res.eq.2)then
          p2comm(1,adrc)=cxxc(cpxy)
          p1comm(2,adrc)=cyyc(cpxy)
        elseif(res.eq.3)then
          p2comm(1,adrc)=cxxc(cpxy)
          p2comm(2,adrc)=cyyc(cpxy)
        elseif(res.eq.4)then
          p1comm(1,adrc)=cxxc(cpxy)
          p2comm(2,adrc)=cyyc(cpxy)
        endif
        if(chcomm(adrc).eq.ctext)then
          if(pstktx.gt.0)then
            if(lstktx(pstktx).gt.0)then ! si longueur nulle on ne fait rien
              lcomm(adrc)=lstktx(pstktx)
              comm(adrc)(1:lcomm(adrc))=stktxt(pstktx)(1:lcomm(adrc))
            endif
          endif
        elseif(chcomm(adrc).eq.ctrait)then
        elseif(chcomm(adrc).eq.ccad)then
        elseif(chcomm(adrc).eq.ciso)then
        elseif(chcomm(adrc).eq.caxe)then
        endif
        call affcom(1,adrc,fmark)    ! tracer la decoration
        cpxy=0
   return
 CASE( 101)    ! action 101 [c_detruire]
        adrc=hitcom(cxxc(cpxy),cyyc(cpxy),tyccom(cpxy),res)
        if(adrc.le.0)then
          call instxt(outfil,
     +   'ERREUR: DETRUIRE DECORATION: MAUVAISE DESIGNATION!')          #FR
c    +   'ERREUR: DETRUIRE DECORATION: WRONG PICKING!')                 #GB
          call afftxt(outfil)
          call dring
          return
        endif
        call affcom(0,adrc,fmark)     ! effacer le decoration
        if(adrc.le.0)return
        if(tracet.ne.0)then
          j=adcomm(fmark)
          i=0
50025     continue
          if(j.gt.0)then
            i=i+1
            if(j.ne.adrc)then
              j=lkcomm(j)
              goto 50025
            endif
          endif
          chcomm(adrc)=vide
          write(tracet,*)' decoration ',i,' nothing'
        endif
c       restitution de la decoration a la free liste
        add=adcomm(fmark)
        prec=0
99971   continue
        if(add.gt.0)then
          if(add.eq.adrc)then
            if(prec.eq.0)then
              adcomm(fmark)=lkcomm(adrc)
            else
              lkcomm(prec)=lkcomm(adrc)
            endif
            lkcomm(adrc)=frcomm
            frcomm=adrc
            cpxy=0
            return
          endif
          prec=add
          add=lkcomm(add)
          goto 99971
        endif
   return
 CASE( 102)    ! action 102 [no_interpretation]
      if(fmark.le.0)return
      itrsdb(1,fmark)=no_interprete
      itrsdb(2,fmark)=no_interprete
      itrsdb(3,fmark)=no_interprete
      call ini_menus
      vnblgc(fmark)=0 ! nombre de lignes de courant memorisees
      tnblgc(fmark)=0 ! nombre de lignes de courant memorisees
      if(tracet.ne.0)then
        write(tracet,*)'with no_interpretation'
      endif
   return
 CASE( 103)    ! action 103 [call_isovaleurs]
      if(fmark.le.0)return
      itrsdb(1,fmark)=isovaleurs
      call ini_isoval  ! mise a jour eventuelle
      call pushmn('isovaleurs')
      call ctrl_iso
      if(tracet.ne.0)then
        write(tracet,*)' with isovalue '
      endif
   return
 CASE( 104)    ! action 104 [nb_isos]
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: ISOVALEUR: PAS DE FENETRE MARQUEE: ABANDON')             #FR
c    +'ERROR: ISOVALUE: NO MARK WINDOW: WE LEAVE')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      nbiso(fmark)=min(max(int(valgr),nbvals(fmark)-1),maxiso)
      if(nbvals(fmark).eq.1)nbiso(fmark)=0     ! cas d'une seule valeur
      call valcur(ptbut,float(nbiso(fmark)))
      call ctrl_iso
      if(tracet.ne.0)then
        write(tracet,*)' with isovalue number',nbiso(fmark)
      endif
   return
 CASE( 105)    ! action 105 [isovaleurs]
      call isovaleur(ptbut,xxcm,yycm)
   return
 CASE( 106)    ! action 106 [edit_iso]
      call edit_iso(ptbut) 
   return
 CASE( 107)    ! action 107 [traits_iso]
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: ISOVALEUR: PAS DE FENETRE MARQUEE: ABANDON')             #FR
c    +'ERROR: ISOVALUE: NO MARK WINDOW: WE LEAVE')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
c    print*,'   CODE DU BOUTON  :"',cod(1:lcod),'"  icod=',icod
      if(filiso(fmark).eq.traits_iso)then
        filiso(fmark)=remplies_iso
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue filling'
        endif
      else
        filiso(fmark)=traits_iso
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue drawing'
        endif
      endif
      call ini_iso1(fmark)
      call ctrl_iso
   return
 CASE( 108)    ! action 108 [surf_vol_iso]
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: ISOVALEUR: PAS DE FENETRE MARQUEE: ABANDON')             #FR
c    +'ERROR: ISOVALUE: NO MARK WINDOW: WE LEAVE')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(sviso(fmark).eq.surfaces_iso)then
        sviso(fmark)=volumes_iso
cx        filiso(fmark)=traits_iso
cx        call ini_iso1(fmark)
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue volume'
        endif
      else
        sviso(fmark)=surfaces_iso
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue surface'
        endif
      endif
      call ini_iso4(fmark)
      call ctrl_iso
   return
 CASE( 109)    ! action 109 [type_trait_iso]
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: ISOVALEUR: PAS DE FENETRE MARQUEE: ABANDON')             #FR
c    +'ERROR: ISOVALUE: NO MARK WINDOW: WE LEAVE')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(drwiso(fmark).eq.continue)then
        drwiso(fmark)=pointille
      elseif(drwiso(fmark).eq.pointille)then
        drwiso(fmark)=tirete
      elseif(drwiso(fmark).eq.tirete)then
        drwiso(fmark)=mixte
      elseif(drwiso(fmark).eq.mixte)then
        drwiso(fmark)=transparent
      elseif(drwiso(fmark).eq.transparent)then
        drwiso(fmark)=continue
      endif
      call ini_iso5(fmark)
      if(tracet.ne.0)then
        write(tracet,*)' with isovalue draw_style',drwiso(fmark)
      endif
   return
 CASE( 110)    ! action 110 [rvbhsl]
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: ISOVALEUR: PAS DE FENETRE MARQUEE: ABANDON')             #FR
c    +'ERROR: ISOVALUE: NO MARK WINDOW: WE LEAVE')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(rvbiso(fmark).eq.rvb)then
        rvbiso(fmark)=hsl
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue hsl'
        endif
      elseif(rvbiso(fmark).eq.hsl)then
        rvbiso(fmark)=rvb
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue rvb'
        endif
      endif
      call ini_iso6(fmark)
      call ctrl_iso
   return
 CASE( 111)    ! action 111 [type_iso]
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: ISOVALEUR: PAS DE FENETRE MARQUEE: ABANDON')             #FR
c    +'ERROR: ISOVALUE: NO MARK WINDOW: WE LEAVE')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(spciso.eq.standard_iso)then
        spciso=arc_en_ciel_iso
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue rain_bow'
        endif
      elseif(spciso.eq.arc_en_ciel_iso)then
        spciso=thermique_iso
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue thermic'
        endif
      elseif(spciso.eq.thermique_iso)then
        spciso=maxi_iso
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue full'
        endif
      elseif(spciso.eq.maxi_iso)then
        spciso=noir_blanc_iso
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue bw'
        endif
      elseif(spciso.eq.noir_blanc_iso)then
        spciso=geo_iso
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue geo'
        endif
      elseif(spciso.eq.geo_iso)then
        spciso=standard_iso
        if(tracet.ne.0)then
          write(tracet,*)' with isovalue standard'
        endif
      endif
      call ini_iso2(fmark)
      call initbas(fmark,0)  ! reinitialise les iso avec le spectre spciso
      call valcur(pticod(nb_isos),float(nbiso(fmark)))
      call ctrl_iso
   return
 CASE( 112)    ! action 112 [sens_spectre_iso]
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: ISOVALEUR: PAS DE FENETRE MARQUEE: ABANDON')             #FR
c    +'ERROR: ISOVALUE: NO MARK WINDOW: WE LEAVE')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      call invbas
      call ctrl_iso
      if(tracet.ne.0)then
        write(tracet,*)' with isovalue direct'
        write(tracet,*)' with isovalue inverse'
      endif
   return
 CASE( 113)    ! action 113 [call_deformees]
      if(fmark.le.0)return
      itrsdb(2,fmark)=deformee
      call ini_deforme
      call pushmn('deformees')
      if(tracet.ne.0)then
        write(tracet,*)' with deformed '
      endif
   return
 CASE( 114)    ! action 114 [coef_def]
      cofdef(fmark)=valgr
      call ini_deforme
      if(tracet.ne.0)then
        write(tracet,*)' with deformed coef ',cofdef(fmark)
      endif
   return
 CASE( 115)    ! action 115 [ech_def]
      echdef(fmark)=nint(valgr)
      call ini_deforme
      if(tracet.ne.0)then
        write(tracet,*)' with deformed scale ',echdef(fmark)
      endif
   return
 CASE( 116)    ! action 116 [type_trait_def]
      if(drwdef(fmark).eq.continue)then
        drwdef(fmark)=pointille
      elseif(drwdef(fmark).eq.pointille)then
        drwdef(fmark)=tirete
      elseif(drwdef(fmark).eq.tirete)then
        drwdef(fmark)=mixte
      elseif(drwdef(fmark).eq.mixte)then
        drwdef(fmark)=transparent
      elseif(drwdef(fmark).eq.transparent)then
        drwdef(fmark)=continue
      endif
      call ini_deforme
      if(tracet.ne.0)then
        write(tracet,*)' with deformed draw_style ',drwdef(fmark)
      endif
   return
 CASE( 117)    ! action 117 [call_vecteur]
      if(fmark.le.0)return
      itrsdb(2,fmark)=vecteur
      call ini_vecteur
      call pushmn('vecteur')
      if(tracet.ne.0)then
        write(tracet,*)' with vector '
      endif
   return
 CASE( 118)    ! action 118 [coef_vect]
      cofvct(fmark)=valgr
      call ini_vecteur
      if(tracet.ne.0)then
        write(tracet,*)' with vector coef ',cofvct(fmark)
      endif
   return
 CASE( 119)    ! action 119 [ech_vect]
      echvct(fmark)=nint(valgr)
      call ini_vecteur
      if(tracet.ne.0)then
        write(tracet,*)' with vector scale ',echvct(fmark)
      endif
   return
 CASE( 120)    ! action 120 [type_trait_vect]
      if(drwvct(fmark).eq.continue)then
        drwvct(fmark)=pointille
      elseif(drwvct(fmark).eq.pointille)then
        drwvct(fmark)=tirete
      elseif(drwvct(fmark).eq.tirete)then
        drwvct(fmark)=mixte
      elseif(drwvct(fmark).eq.mixte)then
        drwvct(fmark)=transparent
      elseif(drwvct(fmark).eq.transparent)then
        drwvct(fmark)=continue
      endif
      call ini_vecteur
      if(tracet.ne.0)then
        write(tracet,*)' with vector draw_style ',drwvct(fmark)
      endif
   return
 CASE( 121)    ! action 121 [style_vect]
      if(typvct(fmark).eq.normale)then
        typvct(fmark)=conique
      elseif(typvct(fmark).eq.conique)then
        typvct(fmark)=prismatique
      elseif(typvct(fmark).eq.prismatique)then
        typvct(fmark)=normale
      endif
      call ini_vecteur
      if(tracet.ne.0)then
        write(tracet,*)' with vector style ',typvct(fmark)
      endif
   return
 CASE( 122)    ! action 122 [pt_critic]
      crivct(fmark)= .not. crivct(fmark)
      call ini_vecteur
      if(tracet.ne.0)then
        if(crivct(fmark))then
          write(tracet,*)' with vector critic .true.'
        else
          write(tracet,*)' with vector critic .false.'
        endif
      endif
   return
 CASE( 123)    ! action 123 [ech_lgn_vect]
      echlgv(fmark)=nint(valgr)
      call ini_vecteur
      if(tracet.ne.0)then
        write(tracet,*)' with vector integral_scale ',echlgv(fmark)
      endif
   return
 CASE( 124)    ! action 124 [cof_lgn_vect]
      coflgv(fmark)=valgr
      call ini_vecteur
      if(tracet.ne.0)then
        write(tracet,*)' with vector integral_coef ',coflgv(fmark)
      endif
   return
 CASE( 125)    ! action 125 [ligne_courant2_on]
      call bonoff(pticod(ligne_courant2),.true.)
      call instxt(outfil,
     + 'Montrez les points de depart des lignes de courant')            #FR
c    + 'show the start point for stream jets')                          #GB
       call afftxt(outfil)
   return
 CASE( 126)    ! action 126 [lgncur2]
c     conversion em % fenetre
      xxcp= (xxcm-f(1,fmark))/(f(2,fmark)-f(1,fmark))   ! empile les coordonnees du clique en % de l'ecran
      yycp= (yycm-f(3,fmark))/(f(4,fmark)-f(3,fmark))   ! empile les coordonnees du clique en % de l'ecran
c      print*,' lgncur2: fenetre=',(f(k,fmark),k=1,4)
c      print*,'          xxcm=',xxcm,' yycm=',yycm
c     +      ,' xxcp=',xxcp,' yycp=',yycp
      if(dimfen(fmark).eq.3)then
        call pushxyz(.false.,xxcp,yycp)     !  la 2ieme designation
        call pushxyz(.false.,xxcp,yycp)     !  la 3ieme designation
        p0(1)=stkxyz(1,mxsktx)
        p0(2)=stkxyz(2,mxsktx)
        p0(3)=stkxyz(3,mxsktx)
      else
        call pushxyz(.false.,xxcp,yycp)     !  la 2ieme designation
        p0(1)=stkxyz(1,1)
        p0(2)=stkxyz(2,1)
        p0(3)=stkxyz(3,1)
      endif
      pskxyz=0
      pstktx=0
      if(vnblgc(fmark).lt.maxlgc)then
        vnblgc(fmark)=vnblgc(fmark)+1
      else
        call instxt(outfil
     +  ,'WARNING:Plus de place pour memoriser les lignes de courant')  #FR
c    +  ,'WARNING:No more room for stream jets')                        #GB
        call afftxt(outfil)
        call dring
      endif
      do i=1,dimfen(fmark)
        vlgcur(i,vnblgc(fmark),fmark)=p0(i)
      enddo
      if(tracet.ne.0)then
        write(tracet,*)' with vector integral_curve '
     +                    ,p0(1),(',',p0(i),i=2,dimfen(fmark))
      endif
      call lgncur2(p0,2,fmark,vecteur,.true.)
   return
 CASE( 127)    ! action 127 [call_tenseur]
      if(fmark.le.0)return
      itrsdb(3,fmark)=tenseur
      call ini_tenseur
      call pushmn('tenseur')
      if(tracet.ne.0)then
        write(tracet,*)' with tensor '
      endif
   return
 CASE( 128)    ! action 128 [coef_tens]
      coftsr(fmark)=valgr
      call ini_tenseur
      if(tracet.ne.0)then
        write(tracet,*)' with tensor coef ',coftsr(fmark)
      endif
   return
 CASE( 129)    ! action 129 [ech_tens]
      echtsr(fmark)=nint(valgr)
      call ini_tenseur
      if(tracet.ne.0)then
        write(tracet,*)' with tensor scale ',echtsr(fmark)
      endif
   return
 CASE( 130)    ! action 130 [type_trait_tens]
      if(drwtsr(fmark).eq.continue)then
        drwtsr(fmark)=pointille
      elseif(drwtsr(fmark).eq.pointille)then
        drwtsr(fmark)=tirete
      elseif(drwtsr(fmark).eq.tirete)then
        drwtsr(fmark)=mixte
      elseif(drwtsr(fmark).eq.mixte)then
        drwtsr(fmark)=transparent
      elseif(drwtsr(fmark).eq.transparent)then
        drwtsr(fmark)=continue
      endif
      call ini_tenseur
      if(tracet.ne.0)then
        write(tracet,*)' with tensor draw_style ',drwtsr(fmark)
      endif
   return
 CASE( 131)    ! action 131 [style_tens]
      if(typtsr(fmark).eq.normale)then
        typtsr(fmark)=conique
      elseif(typtsr(fmark).eq.conique)then
        typtsr(fmark)=prismatique
      elseif(typtsr(fmark).eq.prismatique)then
        typtsr(fmark)=normale
      endif
      call ini_tenseur
      if(tracet.ne.0)then
        write(tracet,*)' with tensor style ',typtsr(fmark)
      endif
   return
 CASE( 132)    ! action 132 [ligne_force_on]
      call bonoff(pticod(ligne_force2),.true.)
      call instxt(outfil,
     + 'Montrez les points de depart des lignes de force')              #FR
c    + 'Show the start point for strenght lines')                       #GB
       call afftxt(outfil)
   return
 CASE( 133)    ! action 133 [lgnfrc2]
c     conversion em % fenetre
      xxcp= (xxcm-f(1,fmark))/(f(2,fmark)-f(1,fmark))   ! empile les coordonnees du clique en % de l'ecran
      yycp= (yycm-f(3,fmark))/(f(4,fmark)-f(3,fmark))   ! empile les coordonnees du clique en % de l'ecran
      if(dimfen(fmark).eq.3)then
        call pushxyz(.false.,xxcp,yycp)     !  la 2ieme designation
        call pushxyz(.false.,xxcp,yycp)     !  la 3ieme designation
        p0(1)=stkxyz(1,mxsktx)
        p0(2)=stkxyz(2,mxsktx)
        p0(3)=stkxyz(3,mxsktx)
      else
        call pushxyz(.false.,xxcp,yycp)     !  la 2ieme designation
        p0(1)=stkxyz(1,1)
        p0(2)=stkxyz(2,1)
        p0(3)=stkxyz(3,1)
      endif
      pskxyz=0
      pstktx=0
      if(tnblgc(fmark).lt.maxlgc)then
        tnblgc(fmark)=tnblgc(fmark)+1
      else
        call instxt(outfil
     +  ,'WARNING:Plus de place pour memoriser les lignes de courant')  #FR
c    +  ,'WARNING:No more room for stream jets')                        #GB
        call afftxt(outfil)
        call dring
      endif
      do i=1,dimfen(fmark)
        tlgcur(i,tnblgc(fmark),fmark)=p0(i)
      enddo
      if(tracet.ne.0)then
        write(tracet,*)' with tensor integral_curve '
     +                    ,p0(1),(',',p0(i),i=2,dimfen(fmark))
      endif
      call lgncur2(p0,2,fmark,tenseur,.true.)
   return
 CASE( 134)    ! action 134 [pt_critict]
      critsr(fmark)= .not. critsr(fmark)
      call ini_tenseur
      if(tracet.ne.0)then
        if(critsr(fmark))then
          write(tracet,*)' with tensor critic .true.'
        else
          write(tracet,*)' with tensor critic .false.'
        endif
      endif
   return
 CASE( 135)    ! action 135 [ech_lgn_tens]
      echlgt(fmark)=nint(valgr)
      call ini_vecteur
      if(tracet.ne.0)then
        write(tracet,*)' with tensor integral_scale ',echlgv(fmark)
      endif
   return
 CASE( 136)    ! action 136 [cof_lgn_tens]
      coflgt(fmark)=valgr
      call ini_vecteur
      if(tracet.ne.0)then
        write(tracet,*)' with tensor integral_coef ',coflgv(fmark)
      endif
   return
 CASE( 137)    ! action 137 [return]
      call popfn('fmenus',1)
      call ini_menus
   return
 CASE( 138)    ! action 138 [pas_compris]
      call instxt(outfil,'ERREUR: ON A RIEN COMPRIS!  Dans analyseur1') #FR
c     call instxt(outfil,'ERROR: WE DO NOR UNDERSTAND!  In analyser1')  #GB
      call instxt(outfil,'-------------------------------------------')
      call afftxt(outfil)
      call dring
      print*,'[pas_compris]: ptbut=',ptbut,' icod=',icod
      if(lcod.ne.0)then
        print*,'  cod= "',cod(1:lcod),'"'
      endif
      if(litm.ne.0)then
        print*,'  itm= "',itm(1:litm),'"'
      endif
   return
 CASE DEFAULT
   print*,"Action inconnue!...",act
 END SELECT
 END FUNCTION 
 END MODULE M_action
