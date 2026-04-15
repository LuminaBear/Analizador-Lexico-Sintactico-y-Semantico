/*                       ANALIZADOR LÉXICO + SINTÁCTICO + SEMÁNTICO                         */

/* OBJETIVO: Construir, en un mismo programa, los analizadores Léxico, Sintáctico Descendente
            Recursivo y Semántico que revisen programas escritos en el lenguaje definido por la
            gramática del documento proporcionado por la profesora.

   Elaborado por: ISAAC TADEO MARTINEZ PEREZ y ALEJANDRO MARTÍNEZ JIMÉNEZ
   (se integró el analizador semántico sin modificar el analizador léxico ni el sintáctico)
*/

/* Opciones de flex  */
%option noyywrap yylineno

%{
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdarg.h>

/* ======================= ESTRUCTURAS DEL ANALIZADOR LÉXICO ======================= */

typedef struct {
    int clase;
    int valor;
} token;

typedef struct {
    int  pos;
    char *nom;
    int  tipo;
} Simbolo;

typedef struct {
    int  pos;
    char *dato;
} Literal;

#define TABLA 1000

Simbolo tabladeSimbolos[TABLA];
int     possimbolo = 0;

Literal tabladeCadenas[TABLA];
int     posCadena = 0;

Literal tabladeReales[TABLA];
int     posReales = 0;

FILE *outLexico = NULL;
FILE *outSintactico = NULL;
FILE *outSemantico = NULL; /* salida semántico */

/* Prototipos */
void Token(int clase, int valor);
int  buscar(const char *id);
int  insertarSimbolo(const char *s);
int  insertarCadena(const char *cadena);
int  insertarReal(const char *real);
void mostrarTablaDeSimbolos(void);
void mostrarTablasDeLiterales(void);
static void tablaLlena(const char *msg) { fputs(msg, stderr); exit(1); }

/* ======================= ESTRUCTURAS DEL ANALIZADOR SINTACTICO ======================= */

#define MAX_ATOMOS 10000

typedef struct {
    char tipo;
    int  val;
    int linea;
} Atom;

static Atom atomos[MAX_ATOMOS];
static int natomos = 0;
static int pos_atom = 0;
static int errores_sintacticos = 0;

/* ======================= ANALIZADOR SEMÁNTICO: DATOS ======================= */

/* mapeo de operadores compuestos (valor del token clase 3) a símbolos de traducción */
static const char *opersSimbolicosByVal[11] = { NULL, "¬*¬", "¬/¬", "¬+¬", "¬-¬", "¬%¬", "¬<<¬", "¬>>¬", "¬&¬", "¬^¬", "¬|¬" };

/* Funciones auxiliares del parser */
void addAtom(char tipo, int val, int linea) {
    if (natomos >= MAX_ATOMOS) {
        fprintf(outSintactico, "ERROR: demasiados atomos (max %d)\n", MAX_ATOMOS);
        exit(1);
    }
    atomos[natomos].tipo = tipo;
    atomos[natomos].val  = val;
    atomos[natomos].linea = linea;
    natomos++;
}

static Atom *curAtom(void) {
    static Atom fin = {0,0};
    if (pos_atom >= natomos) return &fin;
    return &atomos[pos_atom];
}
static void advance(void){ if(pos_atom<natomos) pos_atom++; }
static void error_expected(const char *fmt, ...) {
    errores_sintacticos++;
    va_list ap;
    fprintf(outSintactico, "Error sintáctico en átomo #%d (línea %d): ",
        pos_atom, curAtom()->linea);
    va_start(ap, fmt);
    vfprintf(outSintactico, fmt, ap);
    va_end(ap);
    fprintf(outSintactico, ". Átomo actual: ('%c',%d)\n", curAtom()->tipo ? curAtom()->tipo : '#', curAtom()->val);
}
static int match_char(char c){ if(curAtom()->tipo==c){advance();return 1;} error_expected("se esperaba '%c'", c); return 0;}
static int match_tipo(char t){ if(curAtom()->tipo==t){advance();return 1;} error_expected("se esperaba átomo tipo '%c'", t); return 0;}

/* ======================= DECLARACIONES DE FUNCIONES DEL PARSER ======================= */
void Program(void); void otraFunc(void); void Func(void); void listArg(void); void otroArg(void);
void cuerpo(void); void listaDec(void); void sent_decl(void); void tipo(void); void lista_id(void);
void resto_lista_id(void); void asig_val(void); void constante(void); void E(void); void Eprima(void);
void T(void); void Tprima(void); void F(void); void asig(void); void opAsig(void); void expRel(void);
void opRel(void); void exprLog(void); void exprV(void); void opLog(void); void props(void);
void hacerM(void); void condicion(void); void si_stmt(void); void finalsi(void); void ocaso(void);
void para_stmt(void); void expr(void); void salir_stmt(void); void valRet(void);
void select_stmt(void); void siguiente(void); void LlamaFunc(void); void listP(void); void Param(void);
void parse_start(void); void reset_parser_state(void);

/* ======================= FIN DECLARACIONES ======================= */

%}
/* ======================= EXPRESIONES REGULARES ======================= */
digito     [0-9]
letra_min  [a-z]

%%

[ \t\r\n]+          { } // Ignorar espacios
\"([^\"\n]|\\.)*\"   { } // Ignorar comentario entre comillas

"cadena"    { Token(0, 0); } // Sección de la clase 0: Palabras reservadas 
"caso"      { Token(0, 1); }
"entero"    { Token(0, 2); }
"flotante"  { Token(0, 3); }
"hacer"     { Token(0, 4); }
"mientras"  { Token(0, 5); }
"ocaso"     { Token(0, 6); }
"para"      { Token(0, 7); }
"predet"    { Token(0, 8); }
"salir"     { Token(0, 9); }
"select"    { Token(0,10); }
"si"        { Token(0,11); }
"vacio"     { Token(0,12); } 

[+\-]?{digito}+     { Token(1, atoi(yytext)); } // Sección de la clase 1: Constantes enteras.

{letra_min}+(_{letra_min}+)*(_{digito}+|{digito}+)? { 
    int pos = buscar(yytext);
    if (pos < 0) pos = insertarSimbolo(yytext);
    Token(2, pos);
} // Sección de la clase 2: Identificadores

[+\-]?{digito}+@{digito}+(@@[+\-]?{digito}+)? {
    int idx = insertarReal(yytext);
    Token(6, idx); 
} //Sección de la clase 6: Constantes Reales: 

"¿"([^?\n]|\\.)*"?"               {
    int idx = insertarCadena(yytext);
    Token(7, idx);
}  // Sección de la clase 7: Cadenas con delimitadores ¿ ?

"<<="   { Token(3, 6); } // Sección de la clase 3: Operadores de asignación 
">>="   { Token(3, 7); }
"*="    { Token(3, 1); }
"/="    { Token(3, 2); }
"+="    { Token(3, 3); }
"-="    { Token(3, 4); }
"%="    { Token(3, 5); }
"&="    { Token(3, 8); }
"^="    { Token(3, 9); }
"|="    { Token(3,10); }
"="     { Token(3, 0); }

"\\\\"  { Token(5, 0); } //Sección de la clase 5: Operadores lógicos
"//"    { Token(5, 1); }
"||"    { Token(5, 2); }

"¬+¬"   { Token(8, 0); } //Sección de la clase 8: Operadores aritméticos personalizados
"¬-¬"   { Token(8, 1); }
"¬*¬"   { Token(8, 2); }
"¬/¬"   { Token(8, 3); }
"¬^¬"   { Token(8, 4); }
"¬%¬"   { Token(8, 5); }


"::"    { Token(9, 0); } //Sección de la clase 9: Operadores relacionales
"¿:"    { Token(9, 1); }
">:"    { Token(9, 4); }
"<:"    { Token(9, 5); }
">"     { Token(9, 2); }
"<"     { Token(9, 3); }

"$"     {   Token(4, (int)'$'); } //Sección de la clase 4: Símbolos especiales
"%"     {   Token(4, (int)'%'); }
"("     {   Token(4, (int)'('); }
")"     {   Token(4, (int)')'); }
"{"     {   Token(4, (int)'{'); }
"}"     {   Token(4, (int)'}'); }
"["     {   Token(4, (int)'['); }
"]"     {   Token(4, (int)']'); }
","     {   Token(4, (int)','); }
";"     {   Token(4, (int)';'); }
"."     {   Token(4, (int)'.'); }



. { fprintf(outLexico,"Error Léxico en la línea %d: %s\n",yylineno,yytext); } // Detecta cualquier otro carácter no reconocido y manda un mensaje de error

%%

/*  FUNCIONES AUXILIARES ANALIZADOR LÉXICO  */
int buscar(const char *id){ for(int i=0;i<possimbolo;++i){ if(strcmp(tabladeSimbolos[i].nom,id)==0)return i;} return -1;}
int insertarSimbolo(const char *s){ if(possimbolo>=TABLA)tablaLlena("Tabla de símbolos llena\n");
 tabladeSimbolos[possimbolo].pos=possimbolo; tabladeSimbolos[possimbolo].nom=strdup(s); tabladeSimbolos[possimbolo].tipo=-1; return possimbolo++; }
int insertarCadena(const char *cadena){ if(posCadena>=TABLA)tablaLlena("Tabla de cadenas llena\n");
 tabladeCadenas[posCadena].pos=posCadena; tabladeCadenas[posCadena].dato=strdup(cadena); return posCadena++; }
int insertarReal(const char *real){ if(posReales>=TABLA)tablaLlena("Tabla de reales llena\n");
 tabladeReales[posReales].pos=posReales; tabladeReales[posReales].dato=strdup(real); return posReales++; }

/* FUNCIÓN TOKEN CON INTEGRACIÓN */
void Token(int clase, int valor){
    char tipo=0;
    switch(clase){
        case 0:
            switch(valor){
                case 0: tipo='c';break; 
                case 1: tipo='k';break; 
                case 2: tipo='e';break; 
                case 3: tipo='f';break;
                case 4: tipo='h';break; 
                case 5: tipo='m';break; 
                case 6: tipo='o';break; 
                case 7: tipo='p';break;
                case 8: tipo='t';break; 
                case 9: tipo='x';break; 
                case 10: tipo='q';break; 
                case 11: tipo='y';break;
                case 12: tipo='v';break; 
            }
            break;
        case 1: tipo='i'; break; 
        case 2: tipo='a'; break; 
        case 6: tipo='r'; break; 
        case 7: tipo='s'; break; 
        case 3: tipo='='; break; 
        case 4: tipo=(char)valor; break; 
        case 5: if(valor==0)tipo='\\'; else if(valor==1)tipo='b'; else tipo='#'; break;
        case 8: tipo='+'; break; 
        case 9: tipo='g'; break;
    }

    addAtom(tipo,valor, yylineno);

    // ======= ahora imprime en archivo, no en pantalla ========
    if(clase==2)
        fprintf(outLexico, "[%d],[%d] -> %s\n", clase, valor, tabladeSimbolos[valor].nom);
    else
        fprintf(outLexico, "[%d],[%d]\n", clase, valor);
}


void mostrarTablaDeSimbolos(void){
    fprintf(outLexico, "\nTabla de símbolos\npos  nombre                 tipo\n");
    for(int i=0;i<possimbolo;++i)
        fprintf(outLexico, "%-3d  %-20s   %d\n", tabladeSimbolos[i].pos, tabladeSimbolos[i].nom, tabladeSimbolos[i].tipo);
}

static void imprimirTablaLit(const char *titulo, Literal *tab, int n){
    fprintf(outLexico, "\n%s\npos  dato\n", titulo);
    for(int i=0;i<n;++i)
        fprintf(outLexico, "%-3d  %s\n", tab[i].pos, tab[i].dato);
}


void mostrarTablasDeLiterales(void){
    imprimirTablaLit("Tabla de literales ctes reales",  tabladeReales,  posReales);
    imprimirTablaLit("Tabla de literales ctes cadena",  tabladeCadenas, posCadena);
}

/* IMPLEMENTACIÓN DEL ANALIZADOR SINTÁCTICO*/

/* Program -> Func otraFunc */
void Program(void) {
    /* <Program> → <Func><otraFunc> */
    if (curAtom()->tipo == 'e' || curAtom()->tipo == 'f' || curAtom()->tipo == 'c' || curAtom()->tipo == 'v') {
        Func();
        otraFunc();
    } else {
        error_expected("Inicio de programa: se esperaba <Func> (tipo de retorno)");
    }
}

void otraFunc(void) {
    /* <otraFunc> →<Func><otraFunc> | epsilon */
    while (curAtom()->tipo == 'e' || curAtom()->tipo == 'f' || curAtom()->tipo == 'c' || curAtom()->tipo == 'v') {
        Func();
    }
    /* epsilon: nada */
}

void Func(void) {
    /* <Func> → <tipo> a ( <listArg> ) [ <cuerpo> ] */
    tipo();
    if (!match_tipo('a')) { /* función debe tener identificador */
        if (curAtom()->tipo != '(') {
            return;
        }
    }
    if (!match_char('(')) {
        /* tratar de continuar */
    } else {
        listArg();
        match_char(')');
    }
    if (curAtom()->tipo == '[') {
        match_char('[');
        cuerpo();
        match_char(']');
    } else {
        error_expected("se esperaba '[' comenzando el cuerpo de la función");
    }
}

void listArg(void) {
    /* <listArg> → <tipo> a <otroArg> | epsilon */
    if (curAtom()->tipo == 'e' || curAtom()->tipo == 'f' || curAtom()->tipo == 'c' || curAtom()->tipo == 'v') {
        tipo();
        if (!match_tipo('a')) error_expected("se esperaba un identificador (a) en lista de argumentos");
        otroArg();
    } else {
        /* epsilon */
    }
}

void otroArg(void) {
    /* <otroArg> → ,<tipo>a<otroArg> | epsilon */
    while (curAtom()->tipo == ';') {
        match_char(';');
        tipo();
        if (!match_tipo('a')) error_expected("se esperaba identificador en lista de argumentos");
    }
    /* epsilon */
}

void cuerpo(void) {
    /* <cuerpo> → <listaDec><props> */
    listaDec();
    props();
}

void listaDec(void) {
    /* <listaDec> → epsilon | <sent-decl><listaDec> */
    while (curAtom()->tipo == 'e' || curAtom()->tipo == 'f' || curAtom()->tipo == 'c' || curAtom()->tipo == 'v') {
        sent_decl();
    }
}

void sent_decl(void) {
    /* <sent-decl> →<tipo><lista-id>. */
    tipo();
    lista_id();
    if (!match_char('.')) {
        error_expected("se esperaba '.' al final de la declaración");
        while (curAtom()->tipo && curAtom()->tipo != '.' && curAtom()->tipo != '{' && curAtom()->tipo != '}' ) advance();
        if (curAtom()->tipo == '.') advance();
    }
}

void tipo(void) {
    /* <tipo> → e | f | c | v */
    if (curAtom()->tipo == 'e' || curAtom()->tipo == 'f' || curAtom()->tipo == 'c' || curAtom()->tipo == 'v') {
        advance();
    } else {
        error_expected("se esperaba un tipo (e,f,c,v)");
    }
}

void lista_id(void) {
    /* <lista-id>→ a <asig-val> <resto-lista-id> */
    if (match_tipo('a')) {
        asig_val();
        resto_lista_id();
    } else {
        error_expected("se esperaba identificador (a) en lista de ids");
    }
}

void resto_lista_id(void) {
    /* <resto-lista-id>→ ; <lista-id> | epsilon */
    while (curAtom()->tipo == ';') {
        match_char(';');
        lista_id();
    }
    /* epsilon */
}

void asig_val(void) {
    /* <asig-val>→ = <constante> | epsilon */
    if (curAtom()->tipo == '=') {
        match_char('=');
        constante();
    } else {
        /* epsilon */
    }
}

void constante(void) {
    /* <constante> → i | r | s */
    if (curAtom()->tipo == 'i' || curAtom()->tipo == 'r' || curAtom()->tipo == 's') {
        advance();
    } else {
        error_expected("se esperaba constante (i, r, o s)");
    }
}

/* Expresiones aritméticas E, T, F */

void E(void) {
    T();
    Eprima();
}

void Eprima(void) {
    while (curAtom()->tipo == '+' || curAtom()->tipo == '-') {
        advance();
        T();
    }
}

void T(void) {
    F();
    Tprima();
}

void Tprima(void) {
    while (curAtom()->tipo == '*' || curAtom()->tipo == '/' || curAtom()->tipo == '%' || curAtom()->tipo == '^') {
        advance();
        F();
    }
}

void F(void) {
    if (curAtom()->tipo == '(') {
        match_char('(');
        E();
        match_char(')');
    } else if (curAtom()->tipo == 'a') {
        advance();
    } else if (curAtom()->tipo == 'i' || curAtom()->tipo == 'r' || curAtom()->tipo == 's') {
        advance();
    } else if (curAtom()->tipo == '$') {
        LlamaFunc();
    } else {
        error_expected("se esperaba factor: '(', identificador (a), constante (i,r,s) o llamada ($)");
        advance();
    }
}

/* Asignación */

void asig(void) {
    if (match_tipo('a')) {
        opAsig();
        E();
        if (!match_char('.')) {
            error_expected("se esperaba '.' al final de la asignación");
            while (curAtom()->tipo && curAtom()->tipo != '.' && curAtom()->tipo != '{' && curAtom()->tipo != '}' ) advance();
            if (curAtom()->tipo == '.') advance();
        }
    } else {
        error_expected("se esperaba identificador (a) al inicio de asignación");
    }
}

void opAsig(void) {
    if (curAtom()->tipo == '=') {
        advance();
    } else {
        error_expected("se esperaba operador de asignación");
    }
}
/*  Expresión Relacional  */

void expRel(void) {
    if (match_char('[')) {
        E();
        opRel();
        E();
        match_char(']');
    } else {
        error_expected("se esperaba '[' iniciando expresión relacional");
    }
}

void opRel(void) {
    if (curAtom()->tipo == 'g') {
        advance();
    } else {
        error_expected("se esperaba operador relacional");
    }
}

/* Expresión Lógica */

void exprLog(void) {
    if (curAtom()->tipo == '#') {
        advance();
        match_char('{');
        exprV();
        match_char('}');
    } else if (curAtom()->tipo == '{') {
        match_char('{');
        expRel();
        opLog();
        expRel();
        match_char('}');
    } else {
        error_expected("se esperaba expresión lógica (#{ } o {...})");
    }
}

void exprV(void) {
    if (curAtom()->tipo == '[') {
        expRel();
    } else {
        E();
    }
}

void opLog(void) {
    if (curAtom()->tipo == '\\' || curAtom()->tipo == 'b') {
        advance();
    } else {
        error_expected("se esperaba operador lógico (\\ o b)");
    }
}

/*  Lista de Sentencias  */
void props(void) {
    while (curAtom()->tipo) {
        if (curAtom()->tipo == 'a') {
            asig();
        } else if (curAtom()->tipo == 'h') {
            hacerM();
        } else if (curAtom()->tipo == 'y') {
            si_stmt();
        } else if (curAtom()->tipo == 'p') {
            para_stmt();
        } else if (curAtom()->tipo == 'x') {
            salir_stmt();
        } else if (curAtom()->tipo == 'q') {
            select_stmt();
        } else {
            break;
        }
    }
}

/*  Hacer-Mientras  */
void hacerM(void) {
    if (!match_tipo('h')) return;
    if (!match_char('{')) return;
    props();
    match_char('}');
    if (!match_tipo('m')) {
        error_expected("se esperaba 'm' (mientras) luego de 'hacer' block");
    }
    condicion();
    if (!match_char('.')) {
        error_expected("se esperaba '.' al final de hacer-mientras");
    }
}

/*  Condición: expRel o exprLog  */
void condicion(void) {
    if (curAtom()->tipo == '[') expRel();
    else if (curAtom()->tipo == '#' || curAtom()->tipo == '{') exprLog();
    else error_expected("se esperaba condición (expRel o exprLog)");
}

/* Si / Ocaso */
void si_stmt(void) {
    if (!match_tipo('y')) return;
    condicion();
    match_char('{');
    props();
    match_char('}');
    finalsi();
}

void finalsi(void) {
    if (curAtom()->tipo == 'o') {
        match_char('o');
        ocaso();
    } else {
        /* epsilon */
    }
}

void ocaso(void) {
    if (curAtom()->tipo == 'y') {
        si_stmt();
    } else if (curAtom()->tipo == '{') {
        match_char('{');
        props();
        match_char('}');
    } else {
        error_expected("se esperaba 'si' o '{' en ocaso");
    }
}

/*  Para  */
void para_stmt(void) {
    if (!match_tipo('p')) return;
    match_char('(');
    expr();
    match_char(';');
    condicion();
    match_char(';');
    expr();
    match_char(')');
    match_char('{');
    props();
    match_char('}');
}

void expr(void) {
    if (!match_tipo('a')) {
        error_expected("se esperaba asignación (a opAsig E) en expr");
        return;
    }
    opAsig();
    E();
}

/* Salir */
void salir_stmt(void) {
    if (!match_tipo('x')) return;
    valRet();
    if (!match_char('.')) error_expected("se esperaba '.' al final de salir");
}

void valRet(void) {
    if (curAtom()->tipo == 'a' || curAtom()->tipo == '(' || curAtom()->tipo == 'i' || curAtom()->tipo == 'r' || curAtom()->tipo == 's' || curAtom()->tipo == '$') {
        E();
    } else {
        /* epsilon */
    }
}

/*  Select / Caso / Predet */
void select_stmt(void) {
    if (!match_tipo('q')) return;
    match_char('(');
    if (!match_tipo('a')) error_expected("se esperaba identificador (a) en select");
    match_char(')');
    match_char('{');
    siguiente();
}

void siguiente(void) {
    while (1) {
        if (curAtom()->tipo == 'k') {
            match_char('k');
            if (!match_tipo('i')) error_expected("se esperaba constante entera (i) después de 'caso'");
            match_char('{');
            props();
            match_char('}');
        } else if (curAtom()->tipo == 't') {
            match_char('t');
            match_char('{');
            props();
            match_char('}');
            if (curAtom()->tipo == '}') {
                match_char('}');
            } else {
                error_expected("se esperaba '}' cerrando select después de predet");
            }
            break;
        } else if (curAtom()->tipo == '}') {
            match_char('}');
            break;
        } else {
            error_expected("se esperaba 'caso' (k), 'predet' (t) o '}' en select");
            while (curAtom()->tipo && curAtom()->tipo != '}' ) advance();
            if (curAtom()->tipo == '}') { match_char('}'); break; }
            else break;
        }
    }
}

/* Llamada a función */
void LlamaFunc(void) {
    if (!match_char('$')) return;
    if (!match_tipo('a')) error_expected("se esperaba identificador después de '$' en llamada");
    match_char('(');
    listP();
    match_char(')');
}

void listP(void) {
    if (curAtom()->tipo == ')' ) {
        /* epsilon */
    } else {
        E();
        Param();
    }
}

void Param(void) {
    while (curAtom()->tipo == ';') {
        match_char(';');
        E();
    }
}

/*  Parser control  */

void reset_parser_state(void) {
    pos_atom = 0;
    errores_sintacticos = 0;
}

void parse_start(void) {
    reset_parser_state();
    Program();
    if (curAtom()->tipo != 0) {
        fprintf(outSintactico,
            "Advertencia: quedaron atomos sin consumir comenzando en #%d ('%c',%d)\n",
            pos_atom, curAtom()->tipo ? curAtom()->tipo : '#', curAtom()->val);
    }
    if (errores_sintacticos == 0)
        fprintf(outSintactico, "\nANÁLISIS SINTÁCTICO: El programa es sintácticamente correcto (0 errores).\n");
    else
        fprintf(outSintactico, "\nANÁLISIS SINTÁCTICO: Se encontraron %d error(es) sintáctico(s).\n",
                errores_sintacticos);

    // ====== Mostrar la cadena de átomos como lista ======
    fprintf(outSintactico, "\nCadena de átomos:\n");
    for (int i = 0; i < natomos; i++) {
        fprintf(outSintactico, "%d. ('%c', %d)\n", i + 1, atomos[i].tipo, atomos[i].val);
    }

    // Si quedaron átomos sin consumir
    if (curAtom()->tipo != 0) {
        fprintf(outSintactico,
            "\nAdvertencia: quedaron atomos sin consumir comenzando en #%d ('%c',%d)\n",
            pos_atom, curAtom()->tipo ? curAtom()->tipo : '#', curAtom()->val);
    
        }
    }

/* ======================= ANALIZADOR SEMÁNTICO: IMPLEMENTACIÓN ======================= */

/*
   Estrategia: Sin modificar el analizador léxico ni sintáctico, realizamos un pase semántico
   sobre la cadena de átomos (atomos[]) generada por el léxico en tiempo de análisis.

   1) Actualizar el campo 'tipo' en tabladeSimbolos: buscamos patrones <tipo> a
      en la secuencia de átomos y actualizamos el tipo del identificador siguiente.
   2) Detectar asignaciones con operadores compuestos: patrón a '=' con val != 0
      (donde valor 0 representa '=') y traducirlas a asignación simple desglosada.
*/

/* Helper: mapea átomo de tipo 'e','f','c','v' a entero interno de tipo */
static int tipoAtomToInt(char t) {
    switch(t) {
        case 'e': return 0; /* entero */
        case 'f': return 1; /* flotante */
        case 'c': return 2; /* cadena */
        case 'v': return 3; /* vacio */
        default: return -1;
    }
}

/* Pase 1: actualizar tipos en la tabla de símbolos */
void asignarTiposEnTablaSimbolos(void) {
    for (int i = 0; i < natomos; ++i) {
        char t = atomos[i].tipo;

        if (t == 'e' || t == 'f' || t == 'c' || t == 'v') {
            int tipoInt = tipoAtomToInt(t);

            /* Si es función (tipo a () -> solo tipa la función */
            if (i+2 < natomos && atomos[i+1].tipo == 'a' && atomos[i+2].tipo == '(') {
                int posId = atomos[i+1].val;
                if (posId >= 0 && posId < possimbolo) {
                    tabladeSimbolos[posId].tipo = tipoInt;
                }
                continue;
            }

            /* Si es declaración de variables, recorrer hasta el punto */
            int k = i + 1;
            while (k < natomos && atomos[k].tipo != '.') {
                if (atomos[k].tipo == 'a') {
                    int posId = atomos[k].val;
                    if (posId >= 0 && posId < possimbolo) {
                        tabladeSimbolos[posId].tipo = tipoInt;
                    }
                }
                k++;
            }
        }
    }
}

/* Imprime una representación textual de un átomo para la traducción */
void printAtomForTranslation(Atom A, FILE *out) {
    if (A.tipo == 'i') fprintf(out, "%d", A.val);
    else if (A.tipo == 'r') {
        if (A.val >=0 && A.val < posReales) fprintf(out, "%s", tabladeReales[A.val].dato);
        else fprintf(out, "<real:%d>", A.val);
    }
    else if (A.tipo == 's') {
        if (A.val >=0 && A.val < posCadena) fprintf(out, "%s", tabladeCadenas[A.val].dato);
        else fprintf(out, "<str:%d>", A.val);
    }
    else if (A.tipo == 'a') {
        int p = A.val;
        if (p >=0 && p < possimbolo) fprintf(out, "%s", tabladeSimbolos[p].nom);
        else fprintf(out, "<id:%d>", A.val);
    }
    else if (A.tipo == '=' ) {
        /* operador de asignación: para expresiones internas no esperamos valor significativo */
        fprintf(out, "=");
    }
    else if (A.tipo == 'g') {
        /* operador relacional genérico: imprimir su representación numérica val */
        fprintf(out, "<rel:%d>", A.val);
    }
    else {
        /* si es carácter imprimible común, imprimirlo */
        if (A.tipo >= 32 && A.tipo <= 126) fprintf(out, "%c", A.tipo);
        else fprintf(out, "<t:%d>", A.tipo);
    }
}

/* Traduce una asignación compuesta encontrada en atomos: id (posId) op(val!=0) expresión [inicio..fin] */
void traducirAsignacionCompuesta(int posId, int opVal, int inicioExp, int finExp) {
    if (posId < 0 || posId >= possimbolo) return;
    if (opVal <= 0 || opVal > 10) return; /* 1..10 son compuestos en nuestro mapeo */

    fprintf(outSemantico, "Traducción: %s = %s %s ", tabladeSimbolos[posId].nom, tabladeSimbolos[posId].nom, opersSimbolicosByVal[opVal]);

    for (int k = inicioExp; k <= finExp; ++k) {
        printAtomForTranslation(atomos[k], outSemantico);
    }
    fprintf(outSemantico, ".\n");
}

/* Pase 2: detectar asignaciones compuestas y traducirlas */
void detectarYTraducirAsignaciones(void) {
    for (int i = 0; i < natomos; ++i) {
        /* patrón: a (= with val!=0) ... . */
        if (atomos[i].tipo == 'a') {
            int posId = atomos[i].val;
            if (i+1 < natomos && atomos[i+1].tipo == '=') {
                int opVal = atomos[i+1].val; /* 0 -> simple '=', else compuesto según lexer */
                if (opVal != 0) {
                    /* buscar final de la expresión (el próximo '.') */
                int j = i+2;
                    while (j < natomos && atomos[j].tipo != '.') {
                     if (atomos[j].tipo == '{') break;
                        if (atomos[j].tipo == '}') break;

                     j++;
                }
                int finExp = (j > i+2) ? j-1 : i+2;
                traducirAsignacionCompuesta(posId, opVal, i+2, finExp);
                }
            }
        }
    }
}

/* Función principal que orquesta el análisis semántico */
void analisisSemantico(void) {
    if (!outSemantico) return;
    fprintf(outSemantico, "=== ANALISIS SEMANTICO ===\n\n");

    /* Pase 1: asignar tipos según declaraciones y argumentos */
    asignarTiposEnTablaSimbolos();

    fprintf(outSemantico, "Tabla de símbolos (con tipos actualizados):\n");
    fprintf(outSemantico, "pos  nombre                 tipo\n");
    for (int i = 0; i < possimbolo; ++i) {
        fprintf(outSemantico, "%-3d  %-20s   %d\n", tabladeSimbolos[i].pos, tabladeSimbolos[i].nom, tabladeSimbolos[i].tipo);
    }

    fprintf(outSemantico, "\nTraducción de asignaciones compuestas encontradas:\n");
    detectarYTraducirAsignaciones();
}

/* ======================= FIN ANALIZADOR SEMÁNTICO ======================= */

int main(int argc, char **argv){
    extern FILE *yyin;

    if(argc>1){
        yyin=fopen(argv[1],"r");
        if(!yyin){
            perror("No se pudo abrir el archivo de entrada");
            return 1;
        }
    }

    /* Abrir salida léxica */
    outLexico = fopen("lexico.txt", "w");
    if(!outLexico){
        perror("Error creando lexico.txt");
        return 1;
    }

    /* Abrir salida sintáctica */
    outSintactico = fopen("sintactico.txt", "w");
    if(!outSintactico){
        perror("Error creando sintactico.txt");
        return 1;
    }

    /* Ejecutar analizador léxico */
    fprintf(outLexico, "Tokens (clase,valor):\n");
    yylex();
    mostrarTablaDeSimbolos();
    mostrarTablasDeLiterales();

    /* Ejecutar analizador sintáctico */
    parse_start();

    /* Abrir salida semántica */
    outSemantico = fopen("semantico.txt", "w");
    if(!outSemantico){
        perror("Error creando semantico.txt");
        return 1;
    }

    /* Ejecutar analizador semántico (pase sobre los átomos generados) */
    analisisSemantico();

    /* Cerrar archivos */
    if(yyin && yyin!=stdin) fclose(yyin);
    if(outLexico) fclose(outLexico);
    if(outSintactico) fclose(outSintactico);
    if(outSemantico) fclose(outSemantico);

    return 0;
}
