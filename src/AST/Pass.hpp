//
// Cforall Version 1.0.0 Copyright (C) 2019 University of Waterloo
//
// The contents of this file are covered under the licence agreement in the
// file "LICENCE" distributed with Cforall.
//
// Pass.hpp --
//
// Author           : Thierry Delisle
// Created On       : Thu May 09 15:37:05 2019
// Last Modified By :
// Last Modified On :
// Update Count     :
//

#pragma once
// IWYU pragma: private, include "AST/Pass.hpp"

#include <algorithm>
#include <functional>
#include <type_traits>
#include <list>
#include <stack>

#include "AST/Fwd.hpp"
#include "AST/Node.hpp"

#include "AST/Attribute.hpp"
#include "AST/Decl.hpp"
#include "AST/Expr.hpp"
#include "AST/Init.hpp"
#include "AST/Stmt.hpp"
#include "AST/Type.hpp"

#include "AST/Visitor.hpp"

#include "Common/SemanticError.hpp"

#include "AST/SymbolTable.hpp"

// Private prelude header, needed for some of the magic tricks this class pulls off
#include "AST/Pass.proto.hpp"

namespace ast {
//-------------------------------------------------------------------------------------------------
// Templated visitor type
// To use declare a Pass< YOUR VISITOR TYPE >
// The visitor type should specify the previsit/postvisit for types that are desired.
// Note: previsit/postvisit must be **public** members
//
// Several additional features are available through inheritance
// | PureVisitor           - makes the visitor pure, it never modifies nodes in place and always
//                           clones nodes it needs to make changes to
// | WithConstTypeSubstitution - provides polymorphic const TypeSubstitution * typeSubs for the
//                           current expression
// | WithStmtsToAdd        - provides the ability to insert statements before or after the current
//                           statement by adding new statements into stmtsToAddBefore or
//                           stmtsToAddAfter respectively.
// | WithDeclsToAdd        - provides the ability to insert declarations before or after the
//                           current declarations by adding new DeclStmt into declsToAddBefore or
//                           declsToAddAfter respectively.
// | WithShortCircuiting   - provides the ability to skip visiting child nodes; set visit_children
//                           to false in pre{visit,visit} to skip visiting children
// | WithGuards            - provides the ability to save/restore data like a LIFO stack; to save,
//                           call GuardValue with the variable to save, the variable will
//                           automatically be restored to its previous value after the
//                           corresponding postvisit/postmutate teminates.
// | WithVisitorRef        - provides an pointer to the templated visitor wrapper
// | WithFunctionScope     - provides isInFunction(): whether the current node is inside a
//                           function body
// | WithSymbolTable       - provides symbol table functionality
// | WithScopedAdds        - provides addsBefore / addsAfter, for adding generated
//                           declarations, written as at file scope; each addition is adjusted to
//                           be valid where it lands (file scope or inside a function body)
//
// Other Special Members:
// | beginScope            - A method with no parameters or return value, called each time the
//                           visitor enters a block.
// | endScope              - A method with no parameters or return value, called each time the
//                           visitor leaves a block.
// | result                - Either a method that takes no parameters or a field. If a method (or
//                           callable field) get_result calls it, otherwise the value is returned.
//-------------------------------------------------------------------------------------------------
template< typename core_t >
class Pass final : public ast::Visitor {
public:
	using core_type = core_t;
	using type = Pass<core_t>;

	/// Forward any arguments to the pass constructor
	/// Propagate 'this' if necessary
	template< typename... Args >
	Pass( Args &&... args)
		: core( std::forward<Args>( args )... )
	{
		// After the pass is constructed, check if it wants the have a pointer to the wrapping visitor
		type * const * visitor = __pass::visitor( core, 0 );
		if ( visitor ) {
			*const_cast<type **>( visitor ) = this;
		}
	}

	virtual ~Pass() = default;

	/// A Pass is never copied or moved: accessories (e.g. WithVisitorRef) hold pointers back into
	/// it, which a copy or move would leave pointing at the original. In-place construction,
	/// including `Pass<X> p = { ... };`, needs neither (C++17 guaranteed elision).
	/// `Pass( Pass & )` is deleted too, so a non-const lvalue cannot slip into the forwarding
	/// constructor above.
	Pass( const Pass & ) = delete;
	Pass( Pass & ) = delete;
	Pass( Pass && ) = delete;
	Pass & operator=( const Pass & ) = delete;
	Pass & operator=( Pass && ) = delete;

	/// Storage for the actual pass.
	core_t core;

	/// If the core defines a result, call it if possible, otherwise return it.
	inline auto get_result() -> decltype( __pass::result::get( core, '0' ) ) {
		return __pass::result::get( core, '0' );
	}

	/// Construct and run a pass on a translation unit.
	template< typename... Args >
	static void run( TranslationUnit & decls, Args &&... args ) {
		Pass<core_t> visitor( std::forward<Args>( args )... );
		accept_all( decls, visitor );
	}

	/// Contruct and run a pass on a pointer to extract a value.
	template< typename node_type, typename... Args >
	static auto read( node_type const * node, Args&&... args ) {
		Pass<core_t> visitor( std::forward<Args>( args )... );
		auto const * temp = node->accept( visitor );
		assert( temp == node );
		return visitor.get_result();
	}

	/// Visit function declarations
	const ast::DeclWithType *     visit( const ast::ObjectDecl           * ) override final;
	const ast::DeclWithType *     visit( const ast::FunctionDecl         * ) override final;
	const ast::Decl *             visit( const ast::StructDecl           * ) override final;
	const ast::Decl *             visit( const ast::UnionDecl            * ) override final;
	const ast::Decl *             visit( const ast::EnumDecl             * ) override final;
	const ast::Decl *             visit( const ast::TraitDecl            * ) override final;
	const ast::Decl *             visit( const ast::TypeDecl             * ) override final;
	const ast::Decl *             visit( const ast::TypedefDecl          * ) override final;
	const ast::AsmDecl *          visit( const ast::AsmDecl              * ) override final;
	const ast::DirectiveDecl *    visit( const ast::DirectiveDecl        * ) override final;
	const ast::StaticAssertDecl * visit( const ast::StaticAssertDecl     * ) override final;
	const ast::DeclWithType	*     visit( const ast::InlineMemberDecl     * ) override final;
	const ast::CompoundStmt *     visit( const ast::CompoundStmt         * ) override final;
	const ast::Stmt *             visit( const ast::ExprStmt             * ) override final;
	const ast::Stmt *             visit( const ast::AsmStmt              * ) override final;
	const ast::Stmt *             visit( const ast::DirectiveStmt        * ) override final;
	const ast::Stmt *             visit( const ast::IfStmt               * ) override final;
	const ast::Stmt *             visit( const ast::WhileDoStmt          * ) override final;
	const ast::Stmt *             visit( const ast::ForStmt              * ) override final;
	const ast::Stmt *             visit( const ast::ForeachStmt          * ) override final;
	const ast::Stmt *             visit( const ast::SwitchStmt           * ) override final;
	const ast::CaseClause *       visit( const ast::CaseClause           * ) override final;
	const ast::Stmt *             visit( const ast::BranchStmt           * ) override final;
	const ast::Stmt *             visit( const ast::ReturnStmt           * ) override final;
	const ast::Stmt *             visit( const ast::ThrowStmt            * ) override final;
	const ast::Stmt *             visit( const ast::TryStmt              * ) override final;
	const ast::CatchClause *      visit( const ast::CatchClause          * ) override final;
	const ast::FinallyClause *    visit( const ast::FinallyClause        * ) override final;
	const ast::Stmt *             visit( const ast::SuspendStmt          * ) override final;
	const ast::WhenClause *       visit( const ast::WhenClause           * ) override final;
	const ast::Stmt *             visit( const ast::WaitForStmt          * ) override final;
	const ast::WaitForClause *    visit( const ast::WaitForClause        * ) override final;
	const ast::Stmt *             visit( const ast::WaitUntilStmt        * ) override final;
	const ast::Decl *             visit( const ast::WithStmt             * ) override final;
	const ast::NullStmt *         visit( const ast::NullStmt             * ) override final;
	const ast::Stmt *             visit( const ast::DeclStmt             * ) override final;
	const ast::Stmt *             visit( const ast::ImplicitCtorDtorStmt * ) override final;
	const ast::Stmt *             visit( const ast::MutexStmt            * ) override final;
	const ast::Stmt *             visit( const ast::CorunStmt            * ) override final;
	const ast::Stmt *             visit( const ast::CoforStmt            * ) override final;
	const ast::Expr *             visit( const ast::ApplicationExpr      * ) override final;
	const ast::Expr *             visit( const ast::UntypedExpr          * ) override final;
	const ast::Expr *             visit( const ast::NameExpr             * ) override final;
	const ast::Expr *             visit( const ast::QualifiedNameExpr	 * ) override final;
	const ast::Expr *             visit( const ast::AddressExpr          * ) override final;
	const ast::Expr *             visit( const ast::LabelAddressExpr     * ) override final;
	const ast::Expr *             visit( const ast::CastExpr             * ) override final;
	const ast::Expr *             visit( const ast::KeywordCastExpr      * ) override final;
	const ast::Expr *             visit( const ast::VirtualCastExpr      * ) override final;
	const ast::Expr *             visit( const ast::UntypedMemberExpr    * ) override final;
	const ast::Expr *             visit( const ast::MemberExpr           * ) override final;
	const ast::Expr *             visit( const ast::VariableExpr         * ) override final;
	const ast::Expr *             visit( const ast::ConstantExpr         * ) override final;
	const ast::Expr *             visit( const ast::SizeofExpr           * ) override final;
	const ast::Expr *             visit( const ast::AlignofExpr          * ) override final;
	const ast::Expr *             visit( const ast::CountofExpr          * ) override final;
	const ast::Expr *             visit( const ast::UntypedOffsetofExpr  * ) override final;
	const ast::Expr *             visit( const ast::OffsetofExpr         * ) override final;
	const ast::Expr *             visit( const ast::OffsetPackExpr       * ) override final;
	const ast::Expr *             visit( const ast::LogicalExpr          * ) override final;
	const ast::Expr *             visit( const ast::ConditionalExpr      * ) override final;
	const ast::Expr *             visit( const ast::CommaExpr            * ) override final;
	const ast::Expr *             visit( const ast::TypeExpr             * ) override final;
	const ast::Expr *             visit( const ast::DimensionExpr        * ) override final;
	const ast::Expr *             visit( const ast::AsmExpr              * ) override final;
	const ast::Expr *             visit( const ast::ImplicitCopyCtorExpr * ) override final;
	const ast::Expr *             visit( const ast::ConstructorExpr      * ) override final;
	const ast::Expr *             visit( const ast::CompoundLiteralExpr  * ) override final;
	const ast::Expr *             visit( const ast::RangeExpr            * ) override final;
	const ast::Expr *             visit( const ast::UntypedTupleExpr     * ) override final;
	const ast::Expr *             visit( const ast::TupleExpr            * ) override final;
	const ast::Expr *             visit( const ast::TupleIndexExpr       * ) override final;
	const ast::Expr *             visit( const ast::TupleAssignExpr      * ) override final;
	const ast::Expr *             visit( const ast::StmtExpr             * ) override final;
	const ast::Expr *             visit( const ast::UniqueExpr           * ) override final;
	const ast::Expr *             visit( const ast::UntypedInitExpr      * ) override final;
	const ast::Expr *             visit( const ast::InitExpr             * ) override final;
	const ast::Expr *             visit( const ast::DeletedExpr          * ) override final;
	const ast::Expr *             visit( const ast::DefaultArgExpr       * ) override final;
	const ast::Expr *             visit( const ast::GenericExpr          * ) override final;
	const ast::Type *             visit( const ast::VoidType             * ) override final;
	const ast::Type *             visit( const ast::BasicType            * ) override final;
	const ast::Type *             visit( const ast::PointerType          * ) override final;
	const ast::Type *             visit( const ast::ArrayType            * ) override final;
	const ast::Type *             visit( const ast::ReferenceType        * ) override final;
	const ast::Type *             visit( const ast::QualifiedType        * ) override final;
	const ast::Type *             visit( const ast::FunctionType         * ) override final;
	const ast::Type *             visit( const ast::StructInstType       * ) override final;
	const ast::Type *             visit( const ast::UnionInstType        * ) override final;
	const ast::Type *             visit( const ast::EnumInstType         * ) override final;
	const ast::Type *             visit( const ast::TraitInstType        * ) override final;
	const ast::Type *             visit( const ast::TypeInstType         * ) override final;
	const ast::Type *             visit( const ast::TupleType            * ) override final;
	const ast::Type *             visit( const ast::TypeofType           * ) override final;
	const ast::Type *             visit( const ast::VTableType           * ) override final;
	const ast::Type *             visit( const ast::VarArgsType          * ) override final;
	const ast::Type *             visit( const ast::ZeroType             * ) override final;
	const ast::Type *             visit( const ast::OneType              * ) override final;
	const ast::Type *             visit( const ast::GlobalScopeType      * ) override final;
	const ast::Designation *      visit( const ast::Designation          * ) override final;
	const ast::Init *             visit( const ast::SingleInit           * ) override final;
	const ast::Init *             visit( const ast::ListInit             * ) override final;
	const ast::Init *             visit( const ast::ConstructorInit      * ) override final;
	const ast::Attribute *        visit( const ast::Attribute            * ) override final;
	const ast::TypeSubstitution * visit( const ast::TypeSubstitution     * ) override final;

	template<typename core_type>
	friend void accept_all( std::list< ptr<Decl> > & decls, Pass<core_type>& visitor );

private:

	bool __visit_children() { bool * ptr = __pass::visit_children(core, 0); return ptr ? *ptr : true; }

private:

	/// The return type of the general call_accept function.
	template< typename node_t >
	using call_accept_result_t = __pass::result1<
		typename std::remove_pointer< typename std::result_of<
			decltype(&node_t::accept)(node_t*, type&) >::type >::type
		>;

	template< typename node_t >
	auto call_accept( const node_t * node ) -> call_accept_result_t<node_t>;

	// requests WithStmtsToAdd directly add to this statement, as if it is a compound.
	__pass::result1<ast::Stmt> call_accept_as_compound(const ast::Stmt *);

	// requests type environment to be updated (why is it implemented like this?)
	__pass::result1<ast::Expr> call_accept_top(const ast::Expr *);

	template< template <class...> class container_t >
	__pass::resultNstmt<container_t> call_accept( const container_t< ptr<Stmt> > & );

	template< template <class...> class container_t, typename node_t >
	__pass::resultN< container_t, node_t > call_accept( const container_t< ptr<node_t> > & container );

public:
	/// Logic to call the accept and mutate the parent if needed, delegates call to accept
	template<typename node_t, typename parent_t, typename field_t>
	void maybe_accept(const node_t * &, field_t parent_t::* field);

	template<typename node_t, typename parent_t, typename field_t>
	void maybe_accept_as_compound(const node_t * &, field_t parent_t::* field);

	template<typename node_t, typename parent_t, typename field_t>
	void maybe_accept_top(const node_t * &, field_t parent_t::* field);

private:
	/// Internal RAII guard for symbol table features
	struct guard_symtab {
		guard_symtab( Pass<core_t> & pass ): pass( pass ) { __pass::symtab::enter(pass.core, 0); }
		~guard_symtab()                                   { __pass::symtab::leave(pass.core, 0); }
		Pass<core_t> & pass;
	};

	/// Internal RAII guard for scope features
	struct guard_scope {
		guard_scope( Pass<core_t> & pass ): pass( pass ) { __pass::scope::enter(pass.core, 0); }
		~guard_scope()                                   { __pass::scope::leave(pass.core, 0); }
		Pass<core_t> & pass;
	};

	/// Internal RAII guard for forall substitutions
	struct guard_forall_subs {
		guard_forall_subs( Pass<core_t> & pass, const FunctionType * type )
		: pass( pass ), type( type ) { __pass::forall::enter(pass.core, 0, type ); }
		~guard_forall_subs()         { __pass::forall::leave(pass.core, 0, type ); }
		Pass<core_t> & pass;
		const FunctionType * type;
	};

private:
	bool atFunctionTop = false;
};

/// Apply a pass to an entire translation unit
template<typename core_t>
void accept_all( std::list< ast::ptr<ast::Decl> > &, ast::Pass<core_t> & visitor );

template<typename core_t>
void accept_all( ast::TranslationUnit &, ast::Pass<core_t> & visitor );

//-------------------------------------------------------------------------------------------------
// PASS ACCESSORIES
//-------------------------------------------------------------------------------------------------

/// If used the visitor will always clone nodes.
struct PureVisitor {};

/// Keep track of the nearest parent node's location field.
struct WithCodeLocation {
	const CodeLocation * location = nullptr;
};

/// Keep track of the polymorphic const TypeSubstitution * typeSubs for the current expression.
struct WithConstTypeSubstitution {
	const TypeSubstitution * typeSubs = nullptr;
};

/// Used if visitor requires added statements before or after the current node.
/// The Pass template handles what *before* and *after* means automatically
template< template<class...> class container_t = std::list >
struct WithStmtsToAddX {
	container_t< ptr<Stmt> > stmtsToAddBefore;
	container_t< ptr<Stmt> > stmtsToAddAfter;
};

struct WithStmtsToAdd : public WithStmtsToAddX<> {};

/// Used if visitor requires added declarations before or after the current node.
/// The Pass template handles what *before* and *after* means automatically
template< template<class...> class container_t = std::list >
struct WithDeclsToAddX {
	container_t< ptr<Decl> > declsToAddBefore;
	container_t< ptr<Decl> > declsToAddAfter;
};

struct WithDeclsToAdd : public WithDeclsToAddX<> {};

/// Use if visitation should stop at certain levels
/// set visit_children false of all child nodes should be ignored
struct WithShortCircuiting {
	bool visit_children = true;
};

/// Used to restore values/functions/etc. when the Pass finishes visiting this node
class WithGuards {
	__pass::at_cleanup_t at_cleanup = [](__pass::cleanup_func_t, void*) {
		std::cerr << "No cleanup function was set" << std::endl;
		abort();
	};

	template< typename core_t >
	friend auto __pass::make_value_guard( core_t & core, int )
		-> decltype( __pass::value_guard( core.at_cleanup ) );
public:

	/// When this node is finished being visited, restore the value of a variable
	/// You may assign to the return value to set the new value in the same statement.
	template< typename T >
	T& GuardValue( T& val ) {
		at_cleanup( [ val ]( void * newVal ) {
			* static_cast< T * >( newVal ) = val;
		}, static_cast< void * >( & val ) );
		return val;
	}

	/// On the object, all beginScope now and endScope when the current node is finished being visited
	template< typename T >
	void GuardScope( T& val ) {
		val.beginScope();
		at_cleanup( []( void * val ) {
			static_cast< T * >( val )->endScope();
		}, static_cast< void * >( & val ) );
	}

	/// When this node is finished being visited, call a function
	template< typename Func >
	void GuardAction( Func func ) {
		at_cleanup( [func](void *) { func(); }, nullptr );
	}
};

/// Used to ask whether the current node is inside a function body.
/// The core owns the flag (formerly, the Pass did); the pass maintains its value
/// (via guard_in_function); the derived core can only read it.
struct WithFunctionScope {
	bool isInFunction() const { return inFunction; }

private:
	template< typename, bool > friend struct guard_in_function;
	bool inFunction = false;
};

template< typename core_t, bool = std::is_base_of_v< WithFunctionScope, core_t > >
struct guard_in_function;

/// Marks the core as inside a function body for the guard's lifetime.
template< typename core_t >
struct guard_in_function< core_t, true > {
	guard_in_function( core_t & core ) : scope( core ), old( scope.inFunction ) {
		scope.inFunction = true;
	}
	~guard_in_function() { scope.inFunction = old; }
  private:
	WithFunctionScope & scope;
	bool old;
};

/// No-op, for cores that are not WithFunctionScope.
template< typename core_t >
struct guard_in_function< core_t, false > {
	guard_in_function( core_t & ) {}
};

/// Used to get a pointer to the pass with its wrapped type
template<typename core_t>
struct WithVisitorRef {
	Pass<core_t> * const visitor = nullptr;
};

/// Use when the templated visitor should update the symbol table,
/// that is, when your pass core needs to query the symbol table.
/// Expected setups:
/// - For master passes that kick off at the compilation unit
///   - before resolver: extend WithSymbolTableX<IgnoreErrors>
///   - after resolver: extend WithSymbolTable and use defaults
///   - (FYI, for completeness, the resolver's main pass uses ValidateOnAdd when it kicks off)
/// - For helper passes that kick off at arbitrary points in the AST:
///   - take an existing symbol table as a parameter, extend WithSymbolTable,
///     and construct with WithSymbolTable(const SymbolTable &)
struct WithSymbolTable {
	WithSymbolTable(const ast::SymbolTable & from) : symtab(from) {}
	WithSymbolTable(ast::SymbolTable::ErrorDetection errorMode = ast::SymbolTable::ErrorDetection::AssertClean) : symtab(errorMode) {}
	ast::SymbolTable symtab;
};
template <ast::SymbolTable::ErrorDetection errorMode>
struct WithSymbolTableX : WithSymbolTable {
	WithSymbolTableX() : WithSymbolTable(errorMode) {}
};

/// Used to get a pointer to the wrapping TranslationUnit.
struct WithConstTranslationUnit {
	const TranslationUnit * translationUnit = nullptr;

	const TranslationUnit & transUnit() const {
		assertf( translationUnit, "WithConstTranslationUnit not set-up." );
		return *translationUnit;
	}
};

/// Used to add generated declarations before or after the current node, at file scope or
/// nested inside a function body, without the core deciding how each is written for its scope.
///
/// The core hands over a *draft*, written as it would be at file scope, through the function
/// named for what it contributes (`addsBefore.funcFwd( draft )`, `addsAfter.funcDefn( draft )`,
/// ...). The core chooses the landing site (before or after the visited node); WithScopedAdds
/// makes the draft valid there. At file scope, it is placed unchanged; nested, WithScopedAdds
/// rewrites it as that kind of addition requires (e.g. a function forward becomes `auto`).
///
/// Placement: at file scope, into declsToAdd{Before,After}; nested, always into
/// stmtsToAdd{Before,After}, wrapped in a DeclStmt. Routing every nested addition into the
/// statement lists means a visit never adds both decls and stmts, which Pass forbids.
/// Unlike what WithXToAdd offers natively, WithScopedAdds may purposely generate interleaved
/// declarations and actions.
///
/// A core must route every addition through the WithScopedAdds API. The container bases are not
/// public, so a core cannot reach them except through this class. Pass reaches them by its
/// __pass:: accessors, befriended here. If a core also inherits WithDeclsToAdd or WithStmtsToAdd
/// by another path, the members become ambiguous, Pass silently sees no containers, and every
/// addition is dropped.
///
/// Calling it a With* mixin was not an obviously right naming/placement.  It aggregates existing
/// mixins and does not directly receive service from the pass framework (as all other WithXs do).
/// At its creation time, there were no other utilities with this characteristic.  It should live
/// with other such utilities.
struct WithScopedAdds : public WithFunctionScope,
		private WithDeclsToAdd, private WithStmtsToAdd {
	// Pass finds the containers through these, by a SFINAE probe that fails quietly when the
	// members are inaccessible.  These must match the FIELD_PTR accessors in Pass.proto.hpp.
	// A core that inherits WithScopedAdds privately must befriend these same four accessors
	// itself, or every addition is dropped without a diagnostic.  It must also befriend
	// `template< typename, bool > struct guard_in_function`, for the WithFunctionScope base;
	// leaving that out is a compile error.
	template< typename core_t > friend auto __pass::declsToAddBefore( core_t & core, int ) -> decltype( &core.declsToAddBefore );
	template< typename core_t > friend auto __pass::declsToAddAfter ( core_t & core, int ) -> decltype( &core.declsToAddAfter  );
	template< typename core_t > friend auto __pass::stmtsToAddBefore( core_t & core, int ) -> decltype( &core.stmtsToAddBefore );
	template< typename core_t > friend auto __pass::stmtsToAddAfter ( core_t & core, int ) -> decltype( &core.stmtsToAddAfter  );

	/// One side (before or after the visited node), with a function for each kind of addition.
	/// Each function takes a draft written as at file scope, and places it on this side, valid
	/// for the current scope.
	class Side {
		WithScopedAdds & owner;
		std::list< ptr<Decl> > & decls;
		std::list< ptr<Stmt> > & stmts;

		// Nested, this also removes any `cfa_linkonce`: it is meaningless on a local, and gcc
		// would warn that it ignores it.
		void place( const Decl * decl ) {
			if ( owner.isInFunction() ) {
				if ( auto dwt = dynamic_cast< const DeclWithType * >( decl ) ) {
					auto isLinkOnce = []( const ptr<Attribute> & attr ) {
						return "cfa_linkonce" == attr->name;
					};
					if ( std::any_of( dwt->attributes.begin(), dwt->attributes.end(),
							isLinkOnce ) ) {
						DeclWithType * mut = mutate( dwt );
						erase_if( mut->attributes, isLinkOnce );
						decl = mut;
					}
				}
				stmts.push_back( new DeclStmt( decl->location, decl ) );
			} else {
				decls.push_back( decl );
			}
		}

		// Only for a nested addition that is a statement, not a declaration.
		void place( const Stmt * stmt ) {
			assert( owner.isInFunction() );
			stmts.push_back( stmt );
		}
	public:
		Side( WithScopedAdds & owner, std::list< ptr<Decl> > & decls,
				std::list< ptr<Stmt> > & stmts ) :
			owner( owner ), decls( decls ), stmts( stmts ) {}
		Side( const Side & ) = delete;
		Side & operator=( const Side & ) = delete;

		/// Adds a struct forward declaration.
		/// Placed unchanged at any scope, since a struct forward is valid at any scope.
		void structFwd( const StructDecl * decl ) { place( decl ); }

		/// Adds an object definition.
		/// Placed unchanged at any scope, apart from the placement rule above.
		void objDefnStandalone( const ObjectDecl * decl ) { place( decl ); }

		/// Adds an object forward declaration: one that is defined later and used before then.
		/// Nested, a local cannot be forward-declared, so it becomes a definition with no
		/// initializer, which objDefnCompletion later assigns.  Only a reference can be bound that
		/// way, so only a reference type is accepted, and its own `const` is dropped, so that it
		/// can be rebound.
		void objFwd( const ObjectDecl * decl ) {
			assert( !decl->init );
			if ( owner.isInFunction() ) {
				auto ref = dynamic_cast< const ReferenceType * >( decl->type.get() );
				if ( !ref ) {
					SemanticError( decl->location, "WithScopedAdds: nested object forward must be a reference" );
				}
				ObjectDecl * mut = mutate( decl );
				mut->storage = Storage::Classes();
				ReferenceType * mutRef = mutate( ref );
				mutRef->set_const( false );
				mut->type = mutRef;
				decl = mut;
			}
			place( decl );
		}

		/// Adds the definition that completes an objFwd of the same name.
		/// Nested, the objFwd became an unbound reference, so this becomes the statement that
		/// binds it, `&x = &init;`.  The reference is named, not linked, so overload resolution
		/// picks it by type.
		void objDefnCompletion( const ObjectDecl * decl ) {
			if ( !owner.isInFunction() ) {
				place( decl );
				return;
			}
			auto init = decl->init.as< SingleInit >();
			assert( init );
			const CodeLocation & location = decl->location;
			place( new ExprStmt( location,
				UntypedExpr::createAssign( location,
					new AddressExpr( location, new NameExpr( location, decl->name ) ),
					new AddressExpr( location, init->value ) ) ) );
		}

		/// Adds a function forward declaration (no body).
		/// Nested, this sets its storage class to `auto`, whatever the draft's: no storage
		/// class, or `extern`, would declare a global function, and `static` is invalid on a
		/// nested function.
		void funcFwd( const FunctionDecl * decl ) {
			assert( !decl->stmts );
			if ( owner.isInFunction() ) {
				FunctionDecl * mut = mutate( decl );
				mut->storage = Storage::Auto;
				decl = mut;
			}
			place( decl );
		}

		/// Adds a function definition.
		/// Nested, this removes its storage class, whatever the draft's: `static` is invalid on
		/// a nested function.
		void funcDefn( const FunctionDecl * decl ) {
			assert( decl->stmts );
			if ( owner.isInFunction() ) {
				FunctionDecl * mut = mutate( decl );
				mut->storage = Storage::Classes();
				decl = mut;
			}
			place( decl );
		}
	};

	// Initialized after the bases, so the container references are valid.  The back-reference
	// to *this relies on a Pass core never being copied or moved.
	Side addsBefore{ *this, declsToAddBefore, stmtsToAddBefore };
	Side addsAfter { *this, declsToAddAfter,  stmtsToAddAfter  };
};

}

#include "Common/Stats.hpp"

namespace ast {
extern struct PassVisitorStats {
	size_t depth = 0;
	Stats::Counters::MaxCounter<double> * max;
	Stats::Counters::AverageCounter<double> * avg;
} pass_visitor_stats;
}

#include "AST/Pass.impl.hpp"
