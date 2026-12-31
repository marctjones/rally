// What Rally's Racket sources say of a foreign function, a structure or a number, held against what the system's own headers say
// (rally #987). foreign-check.rkt writes files that include this one; they are compiled and never run.
//
// Racket's types become the types here, "said" types:
//   Int<T>       an integer as wide as T, with or without a sign as T is (an enumeration: as wide)
//   Truth        an int that is only told from 0
//   Real<T>      a float or a double
//   Bool         a C bool of one byte
//   Pointer      any pointer, since _pointer says no more
//   Address<T>   a pointer that Racket has as a number
//   Text<N>      a pointer to characters of N bytes, or to nothing in particular
//   To<K>        a pointer to what K says
//   Items<K>     a pointer to one or more of K, or to a structure of nothing else
//   Unknown      what foreign-check.rkt could not tell
//   Record<M>    a structure laid out as M
//   Function<R, A...>, AnyFunction   a pointer to a function
//   Nothing      void
#pragma once
#include <cstddef>
#include <cstdint>
#include <tuple>
#include <type_traits>

namespace rally {

template <class T> struct Int {};
struct Truth {};
template <class T> struct Real {};
struct Bool {};
struct Pointer {};
template <class T> struct Address {};
template <std::size_t N> struct Text {};
template <class K> struct To {};
template <class K> struct Items {};
struct Unknown {};
template <class M> struct Record {};
template <class R, class... A> struct Function {};
struct AnyFunction {};
struct Nothing {};

template <class T> using bare = std::remove_cv_t<std::remove_reference_t<T>>;
template <class T> constexpr bool scalar_number = std::is_integral_v<T> || std::is_enum_v<T> || std::is_floating_point_v<T>;
// Pointers of C, references, and Objective-C's objects and blocks, of which the library's traits know nothing
template <class T> constexpr bool pointer_like() {
    if constexpr (std::is_reference_v<T>) return true;
    else if constexpr (std::is_void_v<T>) return false;
    else return !scalar_number<T> && !std::is_class_v<T> && !std::is_union_v<T> && !std::is_member_pointer_v<T> && sizeof(T) == sizeof(void *);
}
// What it points to, or void where that cannot be said
template <class T> struct pointee { using type = void; };
template <class T> struct pointee<T *> { using type = std::remove_cv_t<T>; };
template <class T> struct pointee<T &> { using type = std::remove_cv_t<T>; };
template <class T> using target = typename pointee<std::conditional_t<std::is_reference_v<T>, T, std::remove_cv_t<T>>>::type;

template <class T, class K> struct matches : std::false_type {};
template <class T, class K> constexpr bool match() { return matches<std::conditional_t<std::is_reference_v<T>, T, std::remove_cv_t<T>>, K>::value; }

template <class T, class S> struct matches<T, Int<S>> {
    static constexpr bool say() {
        if constexpr (std::is_enum_v<T>) return sizeof(T) == sizeof(S);
        else if constexpr (std::is_integral_v<T>) return !std::is_same_v<T, bool> && sizeof(T) == sizeof(S) && std::is_signed_v<T> == std::is_signed_v<S>;
#if defined(_WIN32)
        // a structure as wide as one register comes in one: LARGE_INTEGER, POINTL
        else if constexpr (std::is_class_v<T> || std::is_union_v<T>) return sizeof(T) == sizeof(S) && sizeof(T) == 8;
#endif
        else return false;
    }
    static constexpr bool value = say();
};
template <class T> struct matches<T, Truth> {
    static constexpr bool say() { if constexpr ((std::is_integral_v<T> && !std::is_same_v<T, bool>) || std::is_enum_v<T>) return sizeof(T) == sizeof(int); else return false; }
    static constexpr bool value = say();
};
template <class T, class S> struct matches<T, Real<S>> : std::is_same<T, S> {};
template <class T> struct matches<T, Bool> {
    static constexpr bool say() { if constexpr (std::is_integral_v<T>) return sizeof(T) == 1; else return false; }
    static constexpr bool value = say();
};
template <class T> struct matches<T, Pointer> : std::bool_constant<pointer_like<T>()> {};
template <class T, class S> struct matches<T, Address<S>> : std::bool_constant<pointer_like<T>() || match<T, Int<S>>()> {};
template <class T, std::size_t N> struct matches<T, Text<N>> {
    static constexpr bool say() {
        using P = target<T>;
        if constexpr (std::is_void_v<P>) return pointer_like<T>();
        else if constexpr (std::is_integral_v<P>) return sizeof(P) == N;
        else return false;
    }
    static constexpr bool value = say();
};
template <class T, class K> struct matches<T, To<K>> {
    static constexpr bool value = pointer_like<T>() && (std::is_void_v<target<T>> || match<target<T>, K>());
};
template <class T, class S> struct matches<T, Items<S>> {
    static constexpr bool say() {
        using P = target<T>;
        if constexpr (std::is_class_v<P>) return true;      // graphene's rectangle, from four floats; its size is not told in Racket
        else return matches<T, To<S>>::value;
    }
    static constexpr bool value = say();
};
template <class T> struct matches<T, Unknown> : std::true_type {};
template <class T, class M> struct matches<T, Record<M>> {
    static constexpr bool say() {
        if constexpr (std::is_class_v<T> || std::is_union_v<T>) return sizeof(T) == sizeof(M) && alignof(T) == alignof(M);
        else return false;
    }
    static constexpr bool value = say();
};
template <class T> struct matches<T, Nothing> : std::is_void<T> {};

// ---- functions -------------------------------------------------------------------------------------

template <class T> struct shape { static constexpr bool known = false; };
template <class R, class... A> struct shape<R(A...)> { static constexpr bool known = true, more = false; using result = R; using arguments = std::tuple<A...>; };
template <class R, class... A> struct shape<R(A..., ...)> { static constexpr bool known = true, more = true; using result = R; using arguments = std::tuple<A...>; };
template <class R, class... A> struct shape<R(A...) noexcept> : shape<R(A...)> {};
template <class R, class... A> struct shape<R(A..., ...) noexcept> : shape<R(A..., ...)> {};
#if defined(__clang__) && defined(__OBJC__)
template <class R, class... A> struct shape<R (^)(A...)> : shape<R(A...)> {};
#endif
template <class T> struct shape<T *> : shape<T> {};
template <class T> struct shape<T *const> : shape<T> {};

// N counts from 1. The compiler's message names these three: which argument, what the header says, and what Racket says
template <int N, class Header, class Racket> struct argument {
    static_assert(match<Header, Racket>(), "an argument's type in Racket is not the header's");
    static constexpr bool ok = true;
};
template <class Header, class Racket> struct result {
    // what a function answers may be let go of, but not a structure, which comes back another way
    static_assert(match<Header, Racket>() || (std::is_same_v<Racket, Nothing> && (scalar_number<bare<Header>> || pointer_like<Header>())),
                  "the result's type in Racket is not the header's");
    static constexpr bool ok = true;
};
template <class Given, class Said, class Counts> struct arguments;
template <class... G, class... S, std::size_t... I> struct arguments<std::tuple<G...>, std::tuple<S...>, std::index_sequence<I...>> {
    static constexpr bool ok = (argument<static_cast<int>(I) + 1, std::tuple_element_t<I, std::tuple<G...>>, std::tuple_element_t<I, std::tuple<S...>>>::ok && ... && true);
};

// fixed: how many arguments come before the "...", or -1 where Racket says of none
template <class F, int Fixed, class R, class... A> struct function {
    using header = shape<F>;
    static_assert(header::known, "this is no function");
    static constexpr std::size_t given = std::tuple_size_v<typename header::arguments>;
    static_assert(!header::more || Fixed >= 0, "the header has \"...\", which Racket has to know: #:varargs-after");
    static_assert(header::more || Fixed < 0, "the header has no \"...\"");
    static_assert(Fixed < 0 || given == static_cast<std::size_t>(Fixed), "the \"...\" begins after another argument");
    static_assert(Fixed >= 0 || given == sizeof...(A), "Racket gives another number of arguments");
    static constexpr std::size_t held = given < sizeof...(A) ? given : sizeof...(A);
    static constexpr bool ok = arguments<typename header::arguments, std::tuple<A...>, std::make_index_sequence<held>>::ok && result<typename header::result, R>::ok;
};

template <class T> struct matches<T, AnyFunction> {
    static constexpr bool value = pointer_like<T>() && (std::is_void_v<target<T>> || shape<T>::known);
};
template <class T, class R, class... A> struct matches<T, Function<R, A...>> {
    static constexpr bool say() {
        if constexpr (shape<T>::known) return function<T, -1, R, A...>::ok;
        else return pointer_like<T>() && std::is_void_v<target<T>>;
    }
    static constexpr bool value = say();
};

// ---- numbers ---------------------------------------------------------------------------------------

// The same number, or the same 32 bits where one side has a sign and the other has none
template <class T> constexpr bool same(T header, long long racket) {
    return static_cast<long long>(header) == racket
        || (sizeof(T) <= 4 && racket >= -2147483648LL && racket <= 4294967295LL && static_cast<std::uint32_t>(static_cast<long long>(header)) == static_cast<std::uint32_t>(racket));
}
constexpr bool same(double header, double racket) { return header == racket; }

// ---- messages --------------------------------------------------------------------------------------

// An argument of a message: it becomes what the header asks for, where that is what Racket gives
template <class K> struct Given {
    template <class T, std::enable_if_t<match<T, K>(), int> = 0> operator T() const;
};
template <class K> Given<K> given();
struct Unread {};       // tellv's: the answer is let go of
template <class Header, class Racket> struct answer {
    static_assert(match<Header, Racket>(), "the answer's type in Racket is not the header's");
    static constexpr bool ok = true;
};
template <class Header> struct answer<Header, Unread> {
    static_assert(!std::is_class_v<Header> || sizeof(Header) <= 16, "a structure comes back another way, and tellv does not know of it");
    static constexpr bool ok = true;
};

}  // namespace rally

#if defined(_MSC_VER)
#define RALLY_PACKED __pragma(pack(push, 1))
#define RALLY_UNPACKED __pragma(pack(pop))
#else
#define RALLY_PACKED _Pragma("pack(push, 1)")
#define RALLY_UNPACKED _Pragma("pack(pop)")
#endif
#define RALLY_MESSAGE(said, ...) static_assert(rally::answer<decltype(__VA_ARGS__), said>::ok, #__VA_ARGS__)

#define RALLY_FUNCTION(name, fixed, ...) static_assert(rally::function<decltype(name), fixed, __VA_ARGS__>::ok, #name)
// a type that the header has a name for
#define RALLY_TYPE(name, fixed, ...) static_assert(rally::function<name, fixed, __VA_ARGS__>::ok, #name)
#define RALLY_NUMBER(expression, number) static_assert(rally::same(expression, number), #expression " is not " #number)
#define RALLY_MIRROR(record, mirror) static_assert(sizeof(record) == sizeof(mirror), "the size of " #record)
#define RALLY_FIELD(record, field, mirror, own, said) \
    static_assert(offsetof(record, field) == offsetof(mirror, own), "where " #record "." #field " is"); \
    static_assert(rally::match<decltype(record::field), said>(), "the type of " #record "." #field)
// a method of a COM interface, whose table is a structure when CINTERFACE is defined
#define RALLY_METHOD(interface, method, index, ...) \
    static_assert(offsetof(interface##Vtbl, method) == (index) * sizeof(void *), "the place of " #interface "::" #method); \
    static_assert(rally::function<decltype(interface##Vtbl::method), -1, __VA_ARGS__>::ok, #interface "::" #method)
