function [M, features] = dummifyData(X, varargin)
%bartmachine.dummifyData The matrix the trees of a model of X split on (R's dummify_data()).
%   [M, features] = bartmachine.dummifyData(X) is rows x features: the numeric columns and an indicator per level of each factor, NaN where a
%   value is missing; features (a cellstr) names its columns, as the Features of a model of X. bartmachine.dummifyData(X, Name, Value, ...)
%   takes the options of bartmachine.bartMachine, of which 'UseMissingData' with 'MissingIndicators' (the indicators M_<feature> of missing values)
%   and 'FactorOrders' change the matrix.
%
%   See also bartmachine.bartMachine, bartmachine.olsResiduals.
[columns, names] = bartmachine.internal.toColumns(X, []);
[engine, call] = bartmachine.internal.parseOptions(varargin, struct('Classification', false), names);
engine.classification = logical(call.Classification);
[M, features] = bartmachine.internal.bartmex('model_matrix', columns, engine);
features = bartmachine.internal.utf8text(features);
end
