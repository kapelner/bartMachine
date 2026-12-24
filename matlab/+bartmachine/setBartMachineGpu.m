function setBartMachineGpu(gpu)
%bartmachine.setBartMachineGpu Whether predictions are computed on a GPU (R's set_bart_machine_gpu()).
%   bartmachine.setBartMachineGpu(gpu), for all models of the session: 'auto' (the default) for the best GPU there is, 'nvidia', 'amd', 'intel', 'apple', or
%   'off', with which a session starts. It needs the GPU library, whose path is the environment variable BARTMACHINE_GPU_LIBRARY. The CPU does the
%   work whenever a GPU cannot.
%
%   See also bartmachine.bartMachineGpuStatus, bartmachine.bartMachineGpuDevices.
if nargin < 1, gpu = 'auto'; end
bartmachine.internal.bartmex('set_gpu', char(gpu));
end
