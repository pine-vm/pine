using Pine.Core.Elm;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.Elm019;
using System.Collections.Generic;

namespace Pine.Elm;

/// <summary>Shares Elm decoding and make results within the caller's compilation session.</summary>
public sealed class ElmAppCache
{
    private readonly Dictionary<PineValue, ElmValue> _pineValueDecodedAsElmValueCache = [];

    private readonly System.Threading.Lock _cachesLock = new();

    private ElmMakeCompilationCache? _elmMake;

    // Keep the lifetime of VM compilations and invocation results tied to the
    // calling compiler session. A one-shot compilation still owns a fresh cache.
    internal ElmMakeCompilationCache ElmMake
    {
        get
        {
            lock (_cachesLock)
            {
                return _elmMake ??= new ElmMakeCompilationCache();
            }
        }
    }

    public Result<string, ElmValue> PineValueDecodedAsElmValue(PineValue pineValue)
    {
        lock (_cachesLock)
        {
            if (_pineValueDecodedAsElmValueCache.TryGetValue(pineValue, out var decoded))
            {
                return decoded;
            }

            var decodeResult =
                ElmValueEncoding.PineValueAsElmValue(
                    pineValue,
                    additionalReusableDecodings:
                    _pineValueDecodedAsElmValueCache,
                    reportNewDecoding:
                    (pineValue, decoding) => _pineValueDecodedAsElmValueCache.TryAdd(pineValue, decoding));

            if (decodeResult.IsOkOrNull() is { } decodedOk)
            {
                _pineValueDecodedAsElmValueCache.TryAdd(pineValue, decodedOk);
            }

            return decodeResult;
        }
    }
}
