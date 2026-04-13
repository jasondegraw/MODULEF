#include <string.h>
#include <suntool/sunview.h>
#include <suntool/canvas.h>

#include "key_board.h"
#include "underscore.h"

Frame frame;
Canvas canvas;
Cursor cursor_input, cursor_wait, cursor_car;
Pixwin *pw;

Event *event;

short int attente;
/* int time; */
float hauteur, largeur, factconv;

char mouse[3] ;

call(getxyc_20)(x,y,c,souris,n)  /*  souris et n  sont la pour compatibilite de l'utilisation */
  float *x,*y;              /*  de zgtxt zstrok et  zgnum */
  char *c;
  char souris[3];
  int *n;
   { int i;
       window_set(canvas, WIN_CURSOR, cursor_input, 0);
       do
       { 
          attente = 1;
          notify_start();
          attente = 0;
          i = event_id(event);
   
       } /* modif f. hecht  aout 90 */
       while( (i != MS_LEFT) && (i != MS_MIDDLE) && (i != MS_RIGHT) && (i > 255 ));
 
       *x = (float) event_x(event) / factconv;
       *y = (hauteur - (float) event_y(event)) / factconv;
       switch ( i ) 
       {  case MS_LEFT:
            *c =  souris[0] ;
            break;
          case MS_MIDDLE:
            *c=   souris[1] ;
            break;
          case MS_RIGHT:
            *c=   souris[2] ;
            break;
          default :
            *c=event_id(event);
            break;  
       } /* end switch(i) */

/*     
       window_set(canvas, WIN_CURSOR, cursor_car, 0);

       do
       {
          attente = 1;
          notify_start();
          attente = 0;

       }
       while(!event_is_ascii(event) );

       sprintf(chaine,"%c",event_id(event)); */

       window_set(canvas, WIN_CURSOR, cursor_wait, 0);
}; /* fin de getxyc_20 */

call(itrct20)(instru, t1, t2, t3, it1, it2, it3, chaine, chainelenght)

int *instru, *it1, *it2, *it3, chainelenght;

float t1[], t2[], t3[];

char chaine[];

/*****************************************************************************/
/*                   Drivers graphique PIXWIN en C                           */
/*****************************************************************************/
/* programmeur : A. MICHEZ CEM USTL MONTPELLIER 11/11/89 tel. 67 14 38 28    */
/*****************************************************************************/

{
   int i;
   char char1;
   int trois=3;
   factconv = 32;
   largeur = (float) ((int) window_get(canvas, WIN_WIDTH) - 1);
   hauteur = (float) ((int) window_get(canvas, WIN_HEIGHT) - 1);

/***************************************/
/* execution de l'instruction 'instru' */
/***************************************/
/* time =100000;  */
   switch( *instru )
   {
/*********************************************/    
/* dialogue d'initialisation                 */
/*********************************************/
    case -1:
       printf("%6d SUNVIEW PIXRECT (entrees possibles)\n",*it1);
       break;

    case -2:
       break;

    case -3:
       break;

/*********************************************/
/* initialisation des peripheriques d'entree */
/*********************************************/

    case 1 :
       mouse[0] = 251 ;
       mouse[1] = 252 ;
       mouse[2] = 253 ;
       
/*     valeurs des touches pour sun    ????    */
       keyboa_.bs=8 ;
       keyboa_.back_space=8 ;
       keyboa_.char_del=8 ;
       keyboa_.cr=13 ;
       keyboa_.retour=13 ;
       keyboa_.del=127 ;
       keyboa_.line_del=21 ;  /* ^U */
       keyboa_.mark=129 ;
       keyboa_.marg_left=132 ;
       keyboa_.cmd=133 ;
       keyboa_.marg_right=134 ;
       keyboa_.pad_left=135 ;
       keyboa_.curs_down=136 ;
       keyboa_.pad_right=137 ;
       keyboa_.curs_left=138 ;
       keyboa_.next_window=139 ;
       keyboa_.curs_right=140 ;
       keyboa_.pad_up=141 ;
       keyboa_.curs_up=142 ;
       keyboa_.pad_down=143 ;
       keyboa_.pop=144 ;
       keyboa_.again=145 ;
       keyboa_.exit=148 ;
       keyboa_.funct0=186 ;
       keyboa_.funct1=192 ;
       keyboa_.funct2=193 ;
       keyboa_.funct3=194 ;
       keyboa_.funct4=195 ;
       keyboa_.funct5=196 ;
       keyboa_.funct6=197 ;
       keyboa_.funct7=198 ;
       keyboa_.funct8=199 ;
       keyboa_.funct9=187 ;
       keyboa_.funct10=0 ;
       keyboa_.funct11=0 ;
       keyboa_.funct12=0 ;
       keyboa_.shell=205 ;
       keyboa_.copy=232 ;
       keyboa_.tpast=233 ;
       keyboa_.grow=234 ;
       keyboa_.hold=235 ;
       keyboa_.cut=236 ;
       keyboa_.undo=237 ;
       keyboa_.move=238 ;
       keyboa_.help=239 ;
/*     en shift  */
       keyboa_.sfunct0=190;
       keyboa_.sfunct1=208;
       keyboa_.sfunct2=209;
       keyboa_.sfunct3=210;
       keyboa_.sfunct4=211;
       keyboa_.sfunct5=212;
       keyboa_.sfunct6=213;
       keyboa_.sfunct7=214;
       keyboa_.sfunct8=215;
       keyboa_.sfunct9=191;
       keyboa_.sfunct10=0;
       keyboa_.sfunct11=0;
       keyboa_.sfunct12=0;
       keyboa_.smarg_right=206;
       keyboa_.spad_left=207;
       keyboa_.scurs_down=216;
       keyboa_.spad_right=217;
       keyboa_.scurs_left=218;
       keyboa_.snext_window=219;
       keyboa_.scurs_right=220;
       keyboa_.spad_up=221;
       keyboa_.scurs_up=222;
       keyboa_.spad_down=219;
       keyboa_.sagain=181;
       keyboa_.sread=182;
       keyboa_.spop=200;

       keyboa_.redraw=254;
       keyboa_.resize=255;
       break;

/*************************/
/* entree d'une position */
/*************************/

    case 2 :
       call(getxyc_20)(t1,t2,&char1,mouse,&trois);
       break;

/**************************************************/
/* entree d'une position et saisie d'un caractere */
/**************************************************/

    case 3 :
       call(getxyc_20)(t1,t2,chaine,mouse,&trois);
       break;

/*****************************/
/* entree d'une ligne brisee */
/*****************************/

    case 4 :
      call(zstrok)(t1,t2,t3,it1,it2,call(getxyc_20),mouse,&trois);  
      break;

/*********************/
/* entree d'un texte */
/*********************/
/*
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       chaine(1:it1(1)) = texte non editable a imprimer
c       it1(1)=nombre de caracteres du texte non editable a imprimer
c       it2(1)=nombre de caracteres maxi a entrer
c       it3(1)=nombre de caracteres du texte editable initial
c       chaine(it1(1)+1:it1(1)+it3(1))=texte editable initial
c     en sortie
c       t3(1),t3(2)=x,y de la fin du texte entre
c       it3(1)=nombre de caracteres entres
c       chaine(it1(1)+1:it1(1)+it3(1))=texte entre
*/
    case 5 :
       call(zgtext)(t1,t2,t3,it1,it2,it3,chaine,call(getxyc_20),mouse,&trois,&chainelenght);  
       break;

/**********************/
/* entree d'un nombre */
/**********************/
/*
c     en entree
c       t1(1)=x de debut du texte a imprimer en c.m.
c       t2(1)=y de debut du texte a imprimer en c.m.
c       chaine(1:it1(1)) = texte a imprimer
c       it1(1)=nombre de caracteres du texte a imprimer
c       it2(1)=type du nombre a entrer ( 0 entier, 1 reel, 2 booleen)
c       it2(2)= contrainte
c                 0=pas de contrainte
c                 1 contraintes min et max sur les nombres
c                    les contraintes se trouvent dans:
c                   it3(1)=min, it3(2)=max pour entiers
c                   t3(1) =min, t3(2) =max pour les reels
c           
c     en sortie
c       suivant le type:
c       it3(3)= nombre entier ou booleen (0=true, 1=false)
c        t3(3)= nombre reel
c       si l'utilisateur tape (rc) on ne modifie pas les variables en out
*/
    case 6 :
       call(zgnum)(t1,t2,t3,it1,it2,it3,chaine,call(getxyc_20),mouse,&trois,&chainelenght); 
       break;

/*******************************/
/* entree d'une identification */
/*******************************/

    case 7 :
/*
       set_echo(PICK, 1, 1);
       await_pick(time, 1, it1[0], it1[1]);
       set_echo(PICK, 1, 0);
*/
       break;

/************************************/
/* dimension de la surface d'entree */
/************************************/

    case 8 :
       t1[0] = 0;
       t1[1] = largeur / factconv;
       t1[2] = 0;
       t1[3] = hauteur / factconv;
       break;


/*    RENVOIE DANS IT1(1) LE NOMBRE TOUCHES DE LA SOURIS
 *            DANS IT2(*) LES CODES ENTIERS DE CES TOUCHES OU 0 SI CODE */
   case 9 :
      it1[0] = 3 ;
      for (i=0 ; i<=2 ; ++i)
        it2[i] = mouse[i] ;
      break;

/****************/
/* autres codes */
/****************/

    default :
       printf("Code inconnu dans itrct20 : %d\n\n",*instru);

   } /* switch( *instru ) */

} /* itrct20_ */


