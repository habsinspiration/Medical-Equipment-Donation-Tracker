Medical Equipment Inventory Management System

## Overview
Enhanced the Medical Equipment Donation Tracker with a comprehensive inventory management system that tracks equipment lifecycle, maintenance schedules, and utilization metrics. This independent feature operates alongside the existing donation/request functionality without interference.

## Technical Implementation
**Core Functions Added:**
- `register-equipment`: Register new medical equipment with detailed metadata
- `record-maintenance`: Track maintenance activities and update condition ratings  
- `assign-equipment` / `return-equipment`: Manage equipment assignments and usage tracking
- `get-equipment-by-category` / `get-equipment-by-location`: Query equipment by type or location
- `calculate-equipment-efficiency`: Advanced analytics for equipment performance

**Key Data Structures:**
- `equipment-inventory`: Comprehensive equipment tracking with condition, status, and usage data
- `maintenance-records`: Detailed maintenance history with cost tracking
- `equipment-utilization`: Real-time assignment and efficiency metrics
- `category-inventory` / `location-inventory`: Optimized querying by type and location

## Testing & Validation
- ✅ Contract passes clarinet check
- ✅ All npm tests successful  
- ✅ CI/CD pipeline configured
- ✅ Clarity v3 compliant with proper error handling