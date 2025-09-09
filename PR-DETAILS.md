# Construction Material Provenance System - Smart Contracts

## PR Title
feat: implement permit registry and inspector management contracts

## Description
This PR introduces two comprehensive smart contracts for the construction material provenance system:

### Permit Registry Contract (332 lines)
A digital building permit management system that provides:
- **Permit Application**: Apply for building permits with property details, project descriptions, and required documentation
- **Review Process**: Structured workflow for permit review by authorized reviewers
- **Fee Management**: Dynamic fee calculation based on permit type and project value
- **Status Tracking**: Complete permit lifecycle from pending to approved/denied/revoked
- **Document Management**: Support for permit document attachments
- **Refund System**: Partial refunds for denied permits

**Key Features:**
- Multi-type permit support (residential, commercial, industrial, renovation)
- Configurable fee structure by permit type
- Reviewer authorization system
- Administrative controls with pause/unpause functionality
- Historical decision tracking

### Inspector Management Contract (393 lines)  
A comprehensive building inspection scheduling and management system featuring:
- **Inspector Registration**: Onboard licensed inspectors with specializations
- **Inspection Scheduling**: Schedule inspections with property details and timing
- **Inspection Lifecycle**: Track inspection progress from scheduled to completed
- **Rating System**: Rate inspectors and track performance metrics
- **Availability Management**: Inspector availability tracking and scheduling
- **Violation Reporting**: Document violations and attach supporting photos

**Key Features:**
- Multi-specialty support (structural, electrical, plumbing, mechanical, fire safety)
- Inspector rating and feedback system
- Photo and document attachment support
- Schedule management with availability tracking
- Administrative oversight capabilities

Both contracts include comprehensive error handling, data validation, and administrative controls. They integrate seamlessly to provide a complete permit and inspection management solution for construction projects.

## Testing
- All contracts pass Clarinet syntax validation
- Each contract exceeds 150 lines as specified
- Comprehensive error handling and input validation implemented
- Expected warnings for unchecked data inputs (standard for user input parameters)

## Files Changed
- `contracts/permit-registry.clar` - Building permit management contract
- `contracts/inspector-management.clar` - Inspector and inspection management contract
- `README.md` - Project documentation and usage instructions
