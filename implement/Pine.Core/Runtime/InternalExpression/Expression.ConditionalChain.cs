using System;
using System.Collections.Immutable;
using System.Linq;

namespace Pine.Core.Runtime.InternalExpression;

public abstract partial record Expression
{
    /// <summary>
    /// Tests conditions in order. The first result other than Pine True selects the false branch;
    /// only when all conditions return True is the true branch evaluated.
    /// </summary>
    public sealed record ConditionalChain : Expression
    {
        /// <summary>The conditions in evaluation order (at least two).</summary>
        public ImmutableList<Expression> Conditions { get; }

        /// <summary>The shared branch on failure.</summary>
        public Expression FalseBranch { get; }

        /// <summary>The branch selected when every condition succeeds.</summary>
        public Expression TrueBranch { get; }

        /// <summary>Creates a chain with at least two conditions and a single pair of branches.</summary>
        public ConditionalChain(ImmutableList<Expression> conditions, Expression falseBranch, Expression trueBranch)
            : this(conditions, falseBranch, trueBranch, Measure(conditions, falseBranch, trueBranch))
        {
        }

        private ConditionalChain(
            ImmutableList<Expression> conditions,
            Expression falseBranch,
            Expression trueBranch,
            (int Hash, Statistics Stats) measures)
            : base(measures.Hash, measures.Stats)
        {
            Conditions = conditions;
            FalseBranch = falseBranch;
            TrueBranch = trueBranch;
        }

        private static (int Hash, Statistics Stats) Measure(
            ImmutableList<Expression> conditions, Expression falseBranch, Expression trueBranch)
        {
            if (conditions.Count < 2)
                throw new ArgumentException("Expected at least two conditions.", nameof(conditions));

            var measures =
                (HashCode.Combine(typeof(ConditionalChain), falseBranch, trueBranch), trueBranch._statistics);

            foreach (var condition in conditions.Reverse())
                measures = PrependMeasures(condition, falseBranch, measures);

            return measures;
        }

        private static (int Hash, Statistics Stats) PrependMeasures(
            Expression condition, Expression falseBranch, (int Hash, Statistics Stats) tail)
        {
            var stats = tail.Stats.IncludeChild(condition).IncludeChild(falseBranch);

            return
                (HashCode.Combine(condition, tail.Hash),
                stats with
                {
                    Subexpressions = stats.Subexpressions + 3,
                    Conditions = stats.Conditions + 1,
                    Depth = Math.Max(stats.Depth, tail.Stats.Depth + 1)
                });
        }

        internal ConditionalChain Prepend(Expression condition) =>
            new(
                Conditions.Insert(0, condition),
                FalseBranch,
                TrueBranch,
                PrependMeasures(condition, FalseBranch, (GetHashCode(), _statistics)));

        internal ConditionalChain MapChildren(Func<Expression, Expression> map)
        {
            var conditions = Conditions;
            var index = 0;

            foreach (var condition in Conditions)
            {
                var mapped = map(condition);

                if (!ReferenceEquals(mapped, condition))
                    conditions = conditions.SetItem(index, mapped);

                index++;
            }

            var whenFalse = map(FalseBranch);
            var whenTrue = map(TrueBranch);

            return
                conditions == Conditions && ReferenceEquals(whenFalse, FalseBranch) &&
                ReferenceEquals(whenTrue, TrueBranch)
                ?
                this
                :
                new ConditionalChain(conditions, whenFalse, whenTrue);
        }

        internal Conditional Expand() =>
            (Conditional)Expand<Expression>(
                static child => child,
                static (condition, whenFalse, whenTrue) => new Conditional(condition, whenFalse, whenTrue));

        internal T Expand<T>(Func<Expression, T> convert, Func<T, T, T, T> conditional)
        {
            var whenFalse = convert(FalseBranch);
            var tail = convert(TrueBranch);

            foreach (var condition in Conditions.Reverse())
                tail = conditional(convert(condition), whenFalse, tail);

            return tail;
        }

        /// <inheritdoc/>
        public bool Equals(ConditionalChain? other) =>
            ReferenceEquals(this, other) ||
            (other is not null &&
            GetHashCode() == other.GetHashCode() &&
            FalseBranch == other.FalseBranch &&
            TrueBranch == other.TrueBranch &&
            Conditions.SequenceEqual(other.Conditions));

        /// <inheritdoc/>
        public override int GetHashCode() => base.GetHashCode();
    }
}
