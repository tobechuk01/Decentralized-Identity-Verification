# Decentralized Identity Verification for Freelancers

A blockchain-based platform where freelancers can build verifiable reputation scores across multiple platforms, with smart contracts automatically releasing payments upon milestone completion and dispute resolution through decentralized arbitration.

## Features

- Freelancer and client registration
- Project creation and milestone management
- Escrow-based payment system
- Reputation scoring system
- Dispute resolution mechanism
- Automatic payment release upon milestone completion

## Smart Contract Functions

### Public Functions
- `register-freelancer`: Register as a freelancer on the platform
- `register-client`: Register as a client on the platform
- `create-project`: Create a new project with milestones
- `create-milestone`: Define project milestones
- `fund-milestone`: Fund milestone escrow
- `submit-milestone-completion`: Submit proof of milestone completion
- `approve-milestone`: Approve completed milestones
- `release-milestone-payment`: Release payment to freelancer
- `create-dispute`: Create a dispute for milestone issues
- `resolve-dispute`: Resolve disputes (admin only)

### Read-Only Functions
- `get-freelancer-profile`: Get freelancer profile information
- `get-client-profile`: Get client profile information
- `get-project-details`: Get project details
- `get-milestone-details`: Get milestone information
- `get-dispute-details`: Get dispute information
- `get-escrow-balance`: Get escrow balance for milestone
- `get-contract-stats`: Get contract statistics

## Testing

Run tests using:
```bash
clarinet test