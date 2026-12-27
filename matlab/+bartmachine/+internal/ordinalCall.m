function [r, features] = ordinalCall(what, columns, codes, engine, o, arguments)
% One of the functions of the engine with many ordinal models (bindings/cpp/bart_ordinal_call.hpp): its results, and the names of the features
[r, features] = bartmachine.internal.bartmex('xordinal', columns, codes, engine, o, what, arguments);
features = bartmachine.internal.utf8text(features);
end
