// This file is part of Desktop App Toolkit,
// a set of libraries for developing nice desktop applications.
//
// For license and copyright information please follow this link:
// https://github.com/desktop-app/legal/blob/master/LEGAL
//
#pragma once

#include "base/basic_types.h"

#include <QtCore/QVector>

namespace tl {

class string_type;

template <typename Accumulator>
struct Writer;

template <typename T>
class vector_type;

template <typename bare>
class boxed : public bare {
	static constexpr bool MoveViaTemporary() {
		if constexpr (requires { typename bare::ResponseType; }) {
			return !std::is_void_v<typename bare::ResponseType>
				&& std::is_move_constructible_v<bare>
				&& std::is_move_assignable_v<bare>
				&& !std::is_trivially_move_assignable_v<bare>;
		} else {
			return std::is_same_v<bare, string_type>;
		}
	}

public:
	using bare::bare;

	boxed() = default;
	boxed(const boxed<bare> &v) = default;
	boxed(boxed<bare> &&v) = default;
	boxed<bare> &operator=(const boxed<bare> &v) & = default;
	boxed<bare> &operator=(boxed<bare> &&v) & = default;
	boxed<bare> &operator=(boxed<bare> &&v)
		& noexcept(std::is_nothrow_move_assignable_v<bare>
			&& std::is_nothrow_move_constructible_v<bare>)
		requires (MoveViaTemporary()) {
		return *this = static_cast<bare&&>(v);
	}
	boxed(const bare &v) : bare(v) {
	}
	boxed(bare &&v) : bare(std::move(v)) {
	}
	boxed<bare> &operator=(const bare &v) & {
		static_cast<bare&>(*this) = v;
		return *this;
	}
	boxed<bare> &operator=(bare &&v) & {
		if constexpr (MoveViaTemporary()) {
			// A swap in a member assignment must not leave our old buffer in v.
			static_cast<bare&>(*this) = bare(std::move(v));
		} else {
			static_cast<bare&>(*this) = std::move(v);
		}
		return *this;
	}

	template <typename Prime>
	[[nodiscard]] bool read(const Prime *&from, const Prime *end, uint32 cons = 0) {
		if (!Reader<Prime>::Has(1, from, end)) {
			return false;
		}
		cons = Reader<Prime>::Get(from, end);
		return bare::read(from, end, cons);
	}
	template <typename Accumulator>
	void write(Accumulator &to) const {
		Writer<Accumulator>::Put(to, bare::type());
		bare::write(to);
	}

	using Unboxed = bare;

};

template <typename T>
class boxed<boxed<T> > {
	using Unboxed = typename T::CantMakeBoxedBoxedType;
};

template <typename T>
struct is_boxed : std::false_type {
};

template <typename T>
struct is_boxed<boxed<T>> : std::true_type {
};

template <typename T>
inline constexpr bool is_boxed_v = is_boxed<T>::value;

} // namespace tl
