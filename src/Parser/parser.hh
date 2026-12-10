/* A Bison parser, made by GNU Bison 3.8.2.  */

/* Bison interface for Yacc-like parsers in C

   Copyright (C) 1984, 1989-1990, 2000-2015, 2018-2021 Free Software Foundation,
   Inc.

   This program is free software: you can redistribute it and/or modify
   it under the terms of the GNU General Public License as published by
   the Free Software Foundation, either version 3 of the License, or
   (at your option) any later version.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with this program.  If not, see <https://www.gnu.org/licenses/>.  */

/* As a special exception, you may create a larger work that contains
   part or all of the Bison parser skeleton and distribute that work
   under terms of your choice, so long as that work isn't itself a
   parser generator using the skeleton or a modified version thereof
   as a parser skeleton.  Alternatively, if you modify or redistribute
   the parser skeleton itself, you may (at your option) remove this
   special exception, which will cause the skeleton and the resulting
   Bison output files to be licensed under the GNU General Public
   License without this special exception.

   This special exception was added by the Free Software Foundation in
   version 2.2 of Bison.  */

/* DO NOT RELY ON FEATURES THAT ARE NOT DOCUMENTED in the manual,
   especially those whose name start with YY_ or yy_.  They are
   private implementation details that can be changed or removed.  */

#ifndef YY_YY_PARSER_PARSER_HH_INCLUDED
# define YY_YY_PARSER_PARSER_HH_INCLUDED
/* Debug traces.  */
#ifndef YYDEBUG
# define YYDEBUG 1
#endif
#if YYDEBUG
extern int yydebug;
#endif

/* Token kinds.  */
#ifndef YYTOKENTYPE
# define YYTOKENTYPE
  enum yytokentype
  {
    YYEMPTY = -2,
    YYEOF = 0,                     /* "end of file"  */
    YYerror = 256,                 /* error  */
    YYUNDEF = 257,                 /* "invalid token"  */
    TYPEDEF = 258,                 /* TYPEDEF  */
    EXTERN = 259,                  /* EXTERN  */
    STATIC = 260,                  /* STATIC  */
    AUTO = 261,                    /* AUTO  */
    REGISTER = 262,                /* REGISTER  */
    THREADLOCALGCC = 263,          /* THREADLOCALGCC  */
    THREADLOCALC11 = 264,          /* THREADLOCALC11  */
    INLINE = 265,                  /* INLINE  */
    FORTRAN = 266,                 /* FORTRAN  */
    NORETURN = 267,                /* NORETURN  */
    CONST = 268,                   /* CONST  */
    VOLATILE = 269,                /* VOLATILE  */
    RESTRICT = 270,                /* RESTRICT  */
    ATOMIC = 271,                  /* ATOMIC  */
    FORALL = 272,                  /* FORALL  */
    MUTEX = 273,                   /* MUTEX  */
    VIRTUAL = 274,                 /* VIRTUAL  */
    VTABLE = 275,                  /* VTABLE  */
    COERCE = 276,                  /* COERCE  */
    VOID = 277,                    /* VOID  */
    CHAR = 278,                    /* CHAR  */
    SHORT = 279,                   /* SHORT  */
    INT = 280,                     /* INT  */
    LONG = 281,                    /* LONG  */
    FLOAT = 282,                   /* FLOAT  */
    DOUBLE = 283,                  /* DOUBLE  */
    SIGNED = 284,                  /* SIGNED  */
    UNSIGNED = 285,                /* UNSIGNED  */
    BOOL = 286,                    /* BOOL  */
    COMPLEX = 287,                 /* COMPLEX  */
    IMAGINARY = 288,               /* IMAGINARY  */
    INT128 = 289,                  /* INT128  */
    UINT128 = 290,                 /* UINT128  */
    FLOAT80 = 291,                 /* FLOAT80  */
    uuFLOAT128 = 292,              /* uuFLOAT128  */
    FLOAT16 = 293,                 /* FLOAT16  */
    FLOAT32 = 294,                 /* FLOAT32  */
    FLOAT32X = 295,                /* FLOAT32X  */
    FLOAT64 = 296,                 /* FLOAT64  */
    FLOAT64X = 297,                /* FLOAT64X  */
    FLOAT128 = 298,                /* FLOAT128  */
    FLOAT128X = 299,               /* FLOAT128X  */
    FLOAT32X4 = 300,               /* FLOAT32X4  */
    FLOAT64X2 = 301,               /* FLOAT64X2  */
    SVFLOAT32 = 302,               /* SVFLOAT32  */
    SVFLOAT64 = 303,               /* SVFLOAT64  */
    SVBOOL = 304,                  /* SVBOOL  */
    DECIMAL32 = 305,               /* DECIMAL32  */
    DECIMAL64 = 306,               /* DECIMAL64  */
    DECIMAL128 = 307,              /* DECIMAL128  */
    ZERO_T = 308,                  /* ZERO_T  */
    ONE_T = 309,                   /* ONE_T  */
    SIZEOF = 310,                  /* SIZEOF  */
    TYPEOF = 311,                  /* TYPEOF  */
    VA_LIST = 312,                 /* VA_LIST  */
    VA_ARG = 313,                  /* VA_ARG  */
    AUTO_TYPE = 314,               /* AUTO_TYPE  */
    COUNTOF = 315,                 /* COUNTOF  */
    OFFSETOF = 316,                /* OFFSETOF  */
    BASETYPEOF = 317,              /* BASETYPEOF  */
    TYPEID = 318,                  /* TYPEID  */
    ENUM = 319,                    /* ENUM  */
    STRUCT = 320,                  /* STRUCT  */
    UNION = 321,                   /* UNION  */
    EXCEPTION = 322,               /* EXCEPTION  */
    GENERATOR = 323,               /* GENERATOR  */
    COROUTINE = 324,               /* COROUTINE  */
    MONITOR = 325,                 /* MONITOR  */
    THREAD = 326,                  /* THREAD  */
    OTYPE = 327,                   /* OTYPE  */
    FTYPE = 328,                   /* FTYPE  */
    DTYPE = 329,                   /* DTYPE  */
    TTYPE = 330,                   /* TTYPE  */
    TRAIT = 331,                   /* TRAIT  */
    LABEL = 332,                   /* LABEL  */
    SUSPEND = 333,                 /* SUSPEND  */
    ATTRIBUTE = 334,               /* ATTRIBUTE  */
    EXTENSION = 335,               /* EXTENSION  */
    IF = 336,                      /* IF  */
    ELSE = 337,                    /* ELSE  */
    SWITCH = 338,                  /* SWITCH  */
    CASE = 339,                    /* CASE  */
    DEFAULT = 340,                 /* DEFAULT  */
    DO = 341,                      /* DO  */
    WHILE = 342,                   /* WHILE  */
    FOR = 343,                     /* FOR  */
    BREAK = 344,                   /* BREAK  */
    CONTINUE = 345,                /* CONTINUE  */
    GOTO = 346,                    /* GOTO  */
    RETURN = 347,                  /* RETURN  */
    ELIF = 348,                    /* ELIF  */
    CHOOSE = 349,                  /* CHOOSE  */
    FALLTHROUGH = 350,             /* FALLTHROUGH  */
    WITH = 351,                    /* WITH  */
    WHEN = 352,                    /* WHEN  */
    WAITFOR = 353,                 /* WAITFOR  */
    WAITUNTIL = 354,               /* WAITUNTIL  */
    CORUN = 355,                   /* CORUN  */
    COFOR = 356,                   /* COFOR  */
    DISABLE = 357,                 /* DISABLE  */
    ENABLE = 358,                  /* ENABLE  */
    TRY = 359,                     /* TRY  */
    THROW = 360,                   /* THROW  */
    THROWRESUME = 361,             /* THROWRESUME  */
    AT = 362,                      /* AT  */
    ASM = 363,                     /* ASM  */
    ALIGNAS = 364,                 /* ALIGNAS  */
    ALIGNOF = 365,                 /* ALIGNOF  */
    __ALIGNOF = 366,               /* __ALIGNOF  */
    GENERIC = 367,                 /* GENERIC  */
    STATICASSERT = 368,            /* STATICASSERT  */
    IDENTIFIER = 369,              /* IDENTIFIER  */
    TYPEDIMname = 370,             /* TYPEDIMname  */
    TYPEDEFname = 371,             /* TYPEDEFname  */
    TYPEGENname = 372,             /* TYPEGENname  */
    TIMEOUT = 373,                 /* TIMEOUT  */
    WAND = 374,                    /* WAND  */
    WOR = 375,                     /* WOR  */
    CATCH = 376,                   /* CATCH  */
    RECOVER = 377,                 /* RECOVER  */
    CATCHRESUME = 378,             /* CATCHRESUME  */
    FIXUP = 379,                   /* FIXUP  */
    FINALLY = 380,                 /* FINALLY  */
    INTEGERconstant = 381,         /* INTEGERconstant  */
    CHARACTERconstant = 382,       /* CHARACTERconstant  */
    STRINGliteral = 383,           /* STRINGliteral  */
    DIRECTIVE = 384,               /* DIRECTIVE  */
    C23_ATTRIBUTE = 385,           /* C23_ATTRIBUTE  */
    FLOATING_DECIMALconstant = 386, /* FLOATING_DECIMALconstant  */
    FLOATING_FRACTIONconstant = 387, /* FLOATING_FRACTIONconstant  */
    FLOATINGconstant = 388,        /* FLOATINGconstant  */
    ARROW = 389,                   /* ARROW  */
    ICR = 390,                     /* ICR  */
    DECR = 391,                    /* DECR  */
    LS = 392,                      /* LS  */
    RS = 393,                      /* RS  */
    LE = 394,                      /* LE  */
    GE = 395,                      /* GE  */
    EQ = 396,                      /* EQ  */
    NE = 397,                      /* NE  */
    ANDAND = 398,                  /* ANDAND  */
    OROR = 399,                    /* OROR  */
    ATTR = 400,                    /* ATTR  */
    ELLIPSIS = 401,                /* ELLIPSIS  */
    EXPassign = 402,               /* EXPassign  */
    MULTassign = 403,              /* MULTassign  */
    DIVassign = 404,               /* DIVassign  */
    MODassign = 405,               /* MODassign  */
    PLUSassign = 406,              /* PLUSassign  */
    MINUSassign = 407,             /* MINUSassign  */
    LSassign = 408,                /* LSassign  */
    RSassign = 409,                /* RSassign  */
    ANDassign = 410,               /* ANDassign  */
    ERassign = 411,                /* ERassign  */
    ORassign = 412,                /* ORassign  */
    ErangeUpLt = 413,              /* ErangeUpLt  */
    ErangeUpLe = 414,              /* ErangeUpLe  */
    ErangeEq = 415,                /* ErangeEq  */
    ErangeNe = 416,                /* ErangeNe  */
    ErangeDownGt = 417,            /* ErangeDownGt  */
    ErangeDownGe = 418,            /* ErangeDownGe  */
    ErangeDownEq = 419,            /* ErangeDownEq  */
    ErangeDownNe = 420,            /* ErangeDownNe  */
    ATassign = 421,                /* ATassign  */
    THEN = 422                     /* THEN  */
  };
  typedef enum yytokentype yytoken_kind_t;
#endif
/* Token kinds.  */
#define YYEMPTY -2
#define YYEOF 0
#define YYerror 256
#define YYUNDEF 257
#define TYPEDEF 258
#define EXTERN 259
#define STATIC 260
#define AUTO 261
#define REGISTER 262
#define THREADLOCALGCC 263
#define THREADLOCALC11 264
#define INLINE 265
#define FORTRAN 266
#define NORETURN 267
#define CONST 268
#define VOLATILE 269
#define RESTRICT 270
#define ATOMIC 271
#define FORALL 272
#define MUTEX 273
#define VIRTUAL 274
#define VTABLE 275
#define COERCE 276
#define VOID 277
#define CHAR 278
#define SHORT 279
#define INT 280
#define LONG 281
#define FLOAT 282
#define DOUBLE 283
#define SIGNED 284
#define UNSIGNED 285
#define BOOL 286
#define COMPLEX 287
#define IMAGINARY 288
#define INT128 289
#define UINT128 290
#define FLOAT80 291
#define uuFLOAT128 292
#define FLOAT16 293
#define FLOAT32 294
#define FLOAT32X 295
#define FLOAT64 296
#define FLOAT64X 297
#define FLOAT128 298
#define FLOAT128X 299
#define FLOAT32X4 300
#define FLOAT64X2 301
#define SVFLOAT32 302
#define SVFLOAT64 303
#define SVBOOL 304
#define DECIMAL32 305
#define DECIMAL64 306
#define DECIMAL128 307
#define ZERO_T 308
#define ONE_T 309
#define SIZEOF 310
#define TYPEOF 311
#define VA_LIST 312
#define VA_ARG 313
#define AUTO_TYPE 314
#define COUNTOF 315
#define OFFSETOF 316
#define BASETYPEOF 317
#define TYPEID 318
#define ENUM 319
#define STRUCT 320
#define UNION 321
#define EXCEPTION 322
#define GENERATOR 323
#define COROUTINE 324
#define MONITOR 325
#define THREAD 326
#define OTYPE 327
#define FTYPE 328
#define DTYPE 329
#define TTYPE 330
#define TRAIT 331
#define LABEL 332
#define SUSPEND 333
#define ATTRIBUTE 334
#define EXTENSION 335
#define IF 336
#define ELSE 337
#define SWITCH 338
#define CASE 339
#define DEFAULT 340
#define DO 341
#define WHILE 342
#define FOR 343
#define BREAK 344
#define CONTINUE 345
#define GOTO 346
#define RETURN 347
#define ELIF 348
#define CHOOSE 349
#define FALLTHROUGH 350
#define WITH 351
#define WHEN 352
#define WAITFOR 353
#define WAITUNTIL 354
#define CORUN 355
#define COFOR 356
#define DISABLE 357
#define ENABLE 358
#define TRY 359
#define THROW 360
#define THROWRESUME 361
#define AT 362
#define ASM 363
#define ALIGNAS 364
#define ALIGNOF 365
#define __ALIGNOF 366
#define GENERIC 367
#define STATICASSERT 368
#define IDENTIFIER 369
#define TYPEDIMname 370
#define TYPEDEFname 371
#define TYPEGENname 372
#define TIMEOUT 373
#define WAND 374
#define WOR 375
#define CATCH 376
#define RECOVER 377
#define CATCHRESUME 378
#define FIXUP 379
#define FINALLY 380
#define INTEGERconstant 381
#define CHARACTERconstant 382
#define STRINGliteral 383
#define DIRECTIVE 384
#define C23_ATTRIBUTE 385
#define FLOATING_DECIMALconstant 386
#define FLOATING_FRACTIONconstant 387
#define FLOATINGconstant 388
#define ARROW 389
#define ICR 390
#define DECR 391
#define LS 392
#define RS 393
#define LE 394
#define GE 395
#define EQ 396
#define NE 397
#define ANDAND 398
#define OROR 399
#define ATTR 400
#define ELLIPSIS 401
#define EXPassign 402
#define MULTassign 403
#define DIVassign 404
#define MODassign 405
#define PLUSassign 406
#define MINUSassign 407
#define LSassign 408
#define RSassign 409
#define ANDassign 410
#define ERassign 411
#define ORassign 412
#define ErangeUpLt 413
#define ErangeUpLe 414
#define ErangeEq 415
#define ErangeNe 416
#define ErangeDownGt 417
#define ErangeDownGe 418
#define ErangeDownEq 419
#define ErangeDownNe 420
#define ATassign 421
#define THEN 422

/* Value type.  */
#if ! defined YYSTYPE && ! defined YYSTYPE_IS_DECLARED
union YYSTYPE
{
#line 328 "/var/lib/jenkins/workspace/Cforall_Distribute_Ref/src/Parser/parser.yy"

	// A raw token can be used.
	Token tok;

	// The general node types hold some generic node or list of nodes.
	DeclarationNode * decl;
	InitializerNode * init;
	ExpressionNode * expr;
	StatementNode * stmt;
	ClauseNode * clause;
	TypeData * type;

	// Special "nodes" containing compound information.
	CondCtrl * ifctrl;
	ForCtrl * forctrl;
	LabelNode * labels;

	// Various flags and single values that become fields later.
	ast::AggregateDecl::Aggregate aggKey;
	ast::TypeDecl::Kind tclass;
	OperKinds oper;
	bool is_volatile;
	EnumHiding enum_hiding;
	ast::ExceptionKind except_kind;
	// String passes ownership with it.
	std::string * str;

	// Narrower node types are used to avoid constant unwrapping.
	ast::WaitForStmt * wfs;
	ast::WaitUntilStmt::ClauseNode * wucn;
	ast::GenericExpr * genexpr;

#line 434 "Parser/parser.hh"

};
typedef union YYSTYPE YYSTYPE;
# define YYSTYPE_IS_TRIVIAL 1
# define YYSTYPE_IS_DECLARED 1
#endif

/* Location type.  */
#if ! defined YYLTYPE && ! defined YYLTYPE_IS_DECLARED
typedef struct YYLTYPE YYLTYPE;
struct YYLTYPE
{
  int first_line;
  int first_column;
  int last_line;
  int last_column;
};
# define YYLTYPE_IS_DECLARED 1
# define YYLTYPE_IS_TRIVIAL 1
#endif


extern YYSTYPE yylval;
extern YYLTYPE yylloc;

int yyparse (void);


#endif /* !YY_YY_PARSER_PARSER_HH_INCLUDED  */
